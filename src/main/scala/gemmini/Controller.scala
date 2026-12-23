
package gemmini

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Paths}
import chisel3._
import chisel3.util._
import org.chipsalliance.cde.config._
import freechips.rocketchip.tile._
import freechips.rocketchip.util.{BundleField, ClockGate}
import freechips.rocketchip.tilelink._
import GemminiISA._
import Util._
import freechips.rocketchip.diplomacy.{AddressSet, IdRange, SimpleDevice, TransferSizes}
import freechips.rocketchip.subsystem.CacheBlockBytes
import freechips.rocketchip.regmapper.{RegField, RegReadFn, RegWriteFn}
import freechips.rocketchip.tilelink.TLRegisterNode
import org.chipsalliance.diplomacy.lazymodule.LazyModule

class GemminiCmd(rob_entries: Int, has_mx: Boolean = false)(implicit p: Parameters) extends Bundle {
  val cmd = new RoCCCommand
  val rob_id = UDValid(UInt(log2Up(rob_entries).W))
  val from_matmul_fsm = Bool()
  val from_conv_fsm = Bool()
  val mx = Option.when(has_mx)(new MxCmdMode)
  def mxMode: MxCmdMode = mx.getOrElse(0.U.asTypeOf(new MxCmdMode))
}

class Gemmini[T <: Data : Arithmetic, U <: Data, V <: Data](val config: GemminiArrayConfig[T, U, V])
                                     (implicit p: Parameters)
  extends LazyRoCC (
    opcodes = config.opcodes,
    nPTWPorts = if (config.use_shared_tlb) 1 else 2) {

  if (config.headerFileName.nonEmpty)   // MX / BF16 configs: software reads the hardware's params YAML instead
    Files.write(Paths.get(config.headerFilePath), config.generateHeader().getBytes(StandardCharsets.UTF_8))
  if (System.getenv("GEMMINI_ONLY_GENERATE_GEMMINI_H") == "1") {
    System.exit(1)
  }

  val xLen = p(TileKey).core.xLen
  val spad = LazyModule(new Scratchpad(config))

  val use_ext_tl_mem = config.use_shared_ext_mem && config.use_tl_ext_mem
  val num_ids = 32 // TODO (richard): move to config
  val spad_base = config.tl_ext_mem_base
  val spad_data_len = config.sp_width_projected / 8
  val acc_data_len = config.meshColumns * config.tileColumns * config.accType.getWidth / 8
  val max_data_len = spad_data_len // max acc_data_len

  val mem_depth = config.sp_bank_entries * spad_data_len / max_data_len
  val mem_width = max_data_len

  println(f"unified shared memory size: ${mem_depth}x${mem_width}x${config.sp_banks}")

  // make scratchpad read and write clients, per bank
  //    _____  ________  _______  ___   ___
  //   / __/ |/_/_  __/ / __/ _ \/ _ | / _ \
  //  / _/_>  <  / /   _\ \/ ___/ __ |/ // /
  // /___/_/|_| /_/   /___/_/  /_/ |_/____/
  // ***************************************
  // HOW TO USE EXTERNAL SCRATCHPAD:
  // the scratchpad MUST BE INSTANTIATED ELSEWHERE if use_ext_tl_mem is enabled,
  // else elaboration will not pass. the scratchpad needs to be dual ported
  // and must be able to serve the entire scratchpad row (config.sp_width) in 1 cycle.
  // three nodes must be hooked up correctly: spad_read_nodes, spad_write_nodes, and spad.spad_writer.node
  // for deadlock avoidance, read and write should not be sharing a single channel anywhere until the SRAMs.
  // see RadianceCluster.scala for an example
  val spad_read_nodes = if (use_ext_tl_mem) TLClientNode(Seq.tabulate(config.sp_banks) {i =>
    TLMasterPortParameters.v1(Seq(TLMasterParameters.v1(
      name = s"spad_read_node_$i",
      sourceId = IdRange(0, num_ids),
      supportsProbe = TransferSizes(mem_width, mem_width),
      supportsGet = TransferSizes(mem_width, mem_width)
    )))
  }) else TLIdentityNode()

  val spad_write_nodes = if (use_ext_tl_mem) TLClientNode(Seq.tabulate(config.sp_banks) { i =>
    TLMasterPortParameters.v1(Seq(TLMasterParameters.v1(
      name = s"spad_write_node_$i",
      sourceId = IdRange(0, num_ids),
      supportsProbe = TransferSizes(mem_width, mem_width),
      supportsPutFull = TransferSizes(mem_width, mem_width),
      supportsPutPartial = TransferSizes(mem_width, mem_width)
    )))
  }) else TLIdentityNode()

  // val acc_read_nodes = if (create_tl_mem) TLClientNode(Seq.tabulate(config.acc_banks) { i =>
  //   TLMasterPortParameters.v1(Seq(TLMasterParameters.v1(name = s"acc_read_node_$i", sourceId = IdRange(0, numIDs))))
  // }) else TLIdentityNode()
  // val acc_write_nodes = if (create_tl_mem) TLClientNode(Seq.tabulate(config.acc_banks) { i =>
  //   TLMasterPortParameters.v1(Seq(TLMasterParameters.v1(name = s"acc_write_node_$i", sourceId = IdRange(0, numIDs))))
  // }) else TLIdentityNode()

  override lazy val module = new GemminiModule(this)
  override val tlNode = if (config.use_dedicated_tl_port) spad.id_node else TLIdentityNode()
  override val atlNode = if (config.use_dedicated_tl_port) TLIdentityNode() else spad.id_node

  val node = if (config.use_dedicated_tl_port) tlNode else atlNode

  // Standalone scale-factor-out Put client; radiance builds (use_shared_ext_mem) expose it as mx_io instead.
  val use_mx_mmio = config.use_mx_scaling && !config.use_shared_ext_mem
  // Scale-factor-out client: a TL Put per mx_requantizer.io.scaleMem_write fire
  val mx_scale_fac_out_client = Option.when(use_mx_mmio) {
    val s = config.scale_mem.get
    val dataBytes = s.ScaleMemWriteDataWidth / 8
    TLClientNode(Seq(TLMasterPortParameters.v1(
      clients = Seq(TLMasterParameters.v2(
        name     = "gemmini-mx-scale-fac-out",
        sourceId = IdRange(0, 1 << 4),
        emits    = TLMasterToSlaveTransferSizes(
          putFull    = TransferSizes(dataBytes, dataBytes),
          putPartial = TransferSizes(dataBytes, dataBytes)
        )
      ))
    )))
  }

  // MX_LOAD_SCALES (funct 27) client: 8-byte TL Gets replayed as scale-mem write beats (the only scale-mem writer)
  val mx_scale_loader_slots = 8   // Gets in flight (one TL source + one 64B reorder slot each)
  val mx_scale_loader_client = Option.when(config.use_mx_scaling) {
    TLClientNode(Seq(TLMasterPortParameters.v1(
      clients = Seq(TLMasterParameters.v1(
        name     = "gemmini-mx-scale-loader",
        sourceId = IdRange(0, mx_scale_loader_slots))))))
  }

  // MX_LOAD_LUT (funct 29) client: TL Gets assembled into the LUT buffer (the only LUT writer; absent without a QuantLut)
  // Gets in flight: 32 once a weight half exceeds 32 codebooks
  val mx_lut_loader_slots = if (config.lut.exists(_.numEntries.head > 64)) 32 else 16
  val mx_lut_loader_client = Option.when(config.use_mx_scaling && config.lut.isDefined) {
    TLClientNode(Seq(TLMasterPortParameters.v1(
      clients = Seq(TLMasterParameters.v1(
        name     = "gemmini-mx-lut-loader",
        sourceId = IdRange(0, mx_lut_loader_slots))))))
  }

  // MX clients attach via tlNode -> sbus; in Radiance only the two loaders exist
  mx_scale_fac_out_client.foreach { client => tlNode := TLBuffer() := client }
  mx_scale_loader_client.foreach  { client => tlNode := TLBuffer() := client }
  mx_lut_loader_client.foreach    { client => tlNode := TLBuffer() := client }
}

class GemminiModule[T <: Data: Arithmetic, U <: Data, V <: Data]
    (outer: Gemmini[T, U, V])
    extends LazyRoCCModuleImp(outer)
    with HasCoreParameters {

  import outer.config._
  import outer.spad

  val ext_mem_io = if (use_shared_ext_mem && !use_tl_ext_mem)
    Some(IO(new ExtSpadMemIO(sp_banks, acc_banks, acc_sub_banks))) else None

  if (outer.use_ext_tl_mem) {
    val ext_mem_spad = outer.spad.module.io.ext_mem.get.spad
    val ext_mem_acc = outer.spad.module.io.ext_mem.get.acc
    val source_counters = Seq.fill(4)(Counter(outer.num_ids))

    def connect(ext_mem: ExtMemIO, bank_base: Int, req_size: Int, r_node: TLBundle, r_edge: TLEdgeOut, r_source: Counter,
                w_node: TLBundle, w_edge: TLEdgeOut, w_source: Counter): Unit = {
      r_node.a.valid := ext_mem.read_req.valid
      r_node.a.bits := r_edge.Get(r_source.value,
        (ext_mem.read_req.bits << req_size.U).asUInt | bank_base.U | outer.spad_base.U,
        req_size.U)._2
      ext_mem.read_req.ready := r_node.a.ready

      val w_shifted_addr = (ext_mem.write_req.bits.addr << req_size.U).asUInt
      val w_mask = (ext_mem.write_req.bits.mask << (w_shifted_addr & (w_edge.manager.beatBytes - 1).U)).asUInt

      w_node.a.valid := ext_mem.write_req.valid
      w_node.a.bits := w_edge.Put(w_source.value,
        w_shifted_addr | bank_base.U | outer.spad_base.U,
        req_size.U, ext_mem.write_req.bits.data, w_mask)._2
      ext_mem.write_req.ready := w_node.a.ready

      ext_mem.read_resp.valid := r_node.d.valid
      ext_mem.read_resp.bits := r_node.d.bits.data
      r_node.d.ready := ext_mem.read_resp.ready

      w_node.d.ready := true.B // writes are not acknowledged in gemmini

      when(ext_mem.read_req.fire) { r_source.inc() }
      when(ext_mem.write_req.fire) { w_source.inc() }
    }
    (outer.spad_read_nodes.out zip outer.spad_write_nodes.out)
      .zipWithIndex.foreach{ case (((r_node, r_edge), (w_node, w_edge)), i) =>
        connect(ext_mem_spad(i), i * outer.mem_depth * outer.mem_width, log2Up(outer.spad_data_len),
          r_node, r_edge, source_counters(0), w_node, w_edge, source_counters(1))
    }


    ext_mem_acc.foreach(_.foreach(x => {
      x.read_resp.bits := 0.U(1.W)
      x.read_resp.valid := false.B
      x.read_req.ready := false.B
      x.write_req.ready := false.B
    }))
    // (outer.acc_read_nodes.out zip outer.acc_write_nodes.out)
    //   .zipWithIndex.foreach { case (((r_node, r_edge), (w_node, w_edge)), i) =>
    //     // TODO (richard): one subbank only for now
    //     connect(ext_mem_acc(i)(0), log2Up(outer.acc_data_len),
    //       r_node, r_edge, source_counters(2), w_node, w_edge, source_counters(3))
    // }
  } else if (use_shared_ext_mem) {
    ext_mem_io.foreach(_ <> outer.spad.module.io.ext_mem.get)
  }

  val tagWidth = 32

  // Counters
  val counters = Module(new CounterController(outer.config.num_counter, outer.xLen))
  // io.resp: counter responses arbitrated with QUEUE_FREE responses (at raw_cmd_q below)
  counters.io.event_io.external_values(0) := 0.U
  counters.io.event_io.event_signal(0) := false.B
  counters.io.in.valid := false.B
  counters.io.in.bits := DontCare
  counters.io.event_io.collect(spad.module.io.counter)

  // TLB
  implicit val edge = outer.spad.id_node.edges.out.head
  val tlb = Module(new FrontendTLB(if (outer.config.use_tl_ext_mem) 3 else 2,
    tlb_size, dma_maxbytes, use_tlb_register_filter, use_firesim_simulation_counters, use_shared_tlb))
  (tlb.io.clients zip outer.spad.module.io.tlb).foreach(t => t._1 <> t._2)

  tlb.io.exp.foreach(_.flush_skip := false.B)
  tlb.io.exp.foreach(_.flush_retry := false.B)

  io.ptw <> tlb.io.ptw

  counters.io.event_io.collect(tlb.io.counter)

  spad.module.io.flush := tlb.io.exp.map(_.flush()).reduce(_ || _)

  val clock_en_reg = RegInit(true.B)
  val gated_clock = if (clock_gate) ClockGate(clock, clock_en_reg, "gemmini_clock_gate") else clock
  outer.spad.module.clock := gated_clock

  //=========================================================================
  // Controllers
  //=========================================================================
  val load_controller = withClock (gated_clock) { Module(new LoadController(outer.config, coreMaxAddrBits, local_addr_t)) }
  val store_controller = withClock (gated_clock) { Module(new StoreController(outer.config, coreMaxAddrBits, local_addr_t)) }
  val ex_controller = withClock (gated_clock) { Module(new ExecuteController(xLen, tagWidth, outer.config)) }
  // lut = None builds the requantizer without a QuantLut (direct formats only); checked on the final config
  val has_quant_lut = outer.config.lut.isDefined
  // act_out nearest finders are limited to the activation's formats
  val lut_config_for_requant: Option[GemminiLUTConfig] =
    (outer.config.spatialArrayInputType, outer.config.spatialArrayWeightType) match {
      case (a: MxFloat, w: MxFloat) if outer.config.use_mx_scaling =>
        val pe = MxFloat.peConfig(a, w)
        require(has_quant_lut || !MxFloat.needsQuantLut(pe),
          s"lut = None but the mesh needs the QuantLut (act ${pe.actArrayFormats.mkString(",")}, " +
          s"wei ${pe.weiArrayFormats.mkString(",")}, quad=${pe.hasMode9}); only FP4 / E4M3-single / widened E3M2 run without a LUT")
        outer.config.lut.map(_.restrictedTo(pe.actFormats))
      case _ => outer.config.lut
    }
  val mx_requantizer = Option.when(outer.config.use_mx_scaling && outer.config.requantizer.isDefined) {
    val q = outer.config.requantizer.get

    Module(new MxRequantizer(
      sp_data_width = outer.config.sp_width,
      sp_addr_width = log2Ceil(outer.config.sp_bank_entries),
      scaleMem_data_width = outer.config.scale_mem.get.ScaleMemWriteDataWidth,
      scaleMem_addr_width = outer.config.scale_mem.get.ScaleMemWriteAddrWidth,
      // on-chip act-scale write-port byte-addr width (same as scale_loader_act uses)
      scaleMemActWriteAddrWidth = outer.config.scale_mem.get.addrBits - 1,
      scaleSize = outer.config.scaleSize,
      scaleMembasewrite = 0, // TODO: add this into the instruction
      lutConfig = lut_config_for_requant,
      sp_bank_entries = outer.config.sp_bank_entries,
      sp_banks = outer.config.sp_banks,
      sp_width = outer.config.sp_width,
      sp_width_projected = outer.config.sp_width_projected,
      iterator_bitwidth = 16,
      meshColumns = outer.config.meshColumns,
      tileColumns = outer.config.tileColumns,
      accType = outer.config.accType,
      weightStorageType = outer.config.weightStorageType,
      config = q,
      flexScales = outer.config.mx_flex_scales,
      fp6Direct = outer.config.mx_fp6_direct
    ))
  }

  // LUT-output SPAD_REQUANT running (driven by the sequencer below): it sets the requantizer's LUT mode and G itself
  val sr_lut_active = WireDefault(false.B)
  val sr_lut_g = WireDefault(0.U(5.W))
  mx_requantizer.foreach { req =>
    require(outer.config.use_mx_scaling, "use_mx_scaling needs to be true if mx_requantizer is defined")
    req.io.scaleMem_write.ready := false.B
    req.io.scale_mem_mvout_base_addr_act := ex_controller.io.mx.get.scale_mem_mvout_base_addr_act
    req.io.quant_lut_update_granularity := Mux(sr_lut_active, sr_lut_g, ex_controller.io.mx.get.quant_lut_update_granularity)
    req.io.sr_lut_rows := sr_lut_active   // act-out codebook = the SPAD_REQUANT beat's row >> G
    req.io.act_lut_halved := ex_controller.io.mx.get.act_lut_halved
    req.io.act_lut_half := ex_controller.io.mx.get.act_lut_half
    req.io.wgt_lut_halved := ex_controller.io.mx.get.wgt_lut_halved
    req.io.wgt_lut_half := ex_controller.io.mx.get.wgt_lut_half
    req.io.wgt_lut_kblock := ex_controller.io.mx.get.wgt_lut_kblock
    req.io.lut_slots := ex_controller.io.mx.get.lut_slots
    // thread the residency flag; the transposed act-write port defaults idle
    req.io.scale_resident := ex_controller.io.mx.get.scale_resident
    req.io.scale_read_act_sel := ex_controller.io.mx.get.scaleMemCntl.scale_mem_read_act_sel
    req.io.scaleMem_write_act_resident.ready := false.B
    // E4M3-quad requant output (4-bit LUT) vs E4M3-single (8-bit): both output format0/altfmt0, split by lut_en.
    req.io.lut_en := ex_controller.io.mx.get.lut_en_out || sr_lut_active
    req.io.out_fp6 := ex_controller.io.mx.get.out_fp6_out   // direct FP6 out: FP6 codes on the 8-bit egress
    req.io.linear_scales := false.B
    req.io.linear_gn := 0.U
    req.io.linear_m := 0.U
    req.io.linear_base := 0.U
    req.io.linear_resident := false.B
    req.io.quant_mode.valid := false.B
    req.io.quant_mode.bits := 0.U
    req.io.sr_tag_in := false.B
  }


  // Radiance-side scale-factor port; scale-mem and LUT contents load only via the funct-27/29 loaders
  val mx_io = Option.when(outer.config.use_mx_scaling && outer.config.use_shared_ext_mem) {
    require(outer.config.requantizer.isDefined, "requantizer needs to be defined if using mx_scaling")
    val s = outer.config.scale_mem.get

    IO(new Bundle {
      val scale_factor_out = Decoupled(new ScalingFactorPutReq(s.ScaleMemWriteAddrWidth, s.ScaleMemWriteDataWidth))
    })
  }

  val sfout_outstanding = WireDefault(0.U(5.W))   // scale-factor-out Puts awaiting their D ack
  val mmio_scale_factor_out =
    if (outer.use_mx_mmio) {
      val s = outer.config.scale_mem.get

      // ------ scale-factor-out: a TL Put per scaleMem_write fire ------
      val sfout_wire = {
        val w = Wire(Flipped(Decoupled(new ScalingFactorPutReq(
          s.ScaleMemWriteAddrWidth, s.ScaleMemWriteDataWidth))))

        val (node, edge) = outer.mx_scale_fac_out_client.get.out.head
        val dataBytes = s.ScaleMemWriteDataWidth / 8
        val beatBytes = node.params.dataBits / 8
        val nBeats    = (dataBytes + beatBytes - 1) / beatBytes

        // latch the request, then burst the Put from the latched copy (one source for all beats)
        val busy   = RegInit(false.B)
        val req    = Reg(new ScalingFactorPutReq(s.ScaleMemWriteAddrWidth, s.ScaleMemWriteDataWidth))
        val beat   = RegInit(0.U(log2Ceil(nBeats + 1).W))
        val source = RegInit(0.U(4.W))
        val inflight = RegInit(0.U(16.W))   // sources awaiting their AccessAck
        w.ready := !busy && !inflight(source)
        when (w.fire) { req := w.bits; busy := true.B; beat := 0.U }

        val dataVec = req.data.asTypeOf(Vec(nBeats, UInt((beatBytes * 8).W)))
        val last = beat === (nBeats - 1).U
        // A Put narrower than the beat must sit in the byte lanes its address selects (the mask does).
        val beatData = if (dataBytes < beatBytes)
          (req.data.pad(beatBytes * 8) << (req.addr(log2Ceil(beatBytes) - 1, 0) << 3))(beatBytes * 8 - 1, 0)
        else dataVec(beat)
        // byte mask: a full word is a PutFull; a [GN][M] column-end word is a PutPartial of its valid bytes
        val maskVec  = req.mask.asTypeOf(Vec(nBeats, UInt(beatBytes.W)))
        val beatMask = if (dataBytes < beatBytes)
          (req.mask.pad(beatBytes) << req.addr(log2Ceil(beatBytes) - 1, 0))(beatBytes - 1, 0)
        else maskVec(beat)
        val putFull  = edge.Put(fromSource = source, toAddress = req.addr, lgSize = log2Ceil(dataBytes).U, data = dataVec(0))._2
        val putPart  = edge.Put(fromSource = source, toAddress = req.addr, lgSize = log2Ceil(dataBytes).U, data = dataVec(0),
                         mask = beatMask)._2
        node.a.valid     := busy
        node.a.bits      := Mux(req.mask.andR, putFull, putPart)
        node.a.bits.data := beatData
        node.d.ready     := true.B
        when (busy && node.a.fire) {
          beat := beat + 1.U
          when (last) { busy := false.B; beat := 0.U; source := source + 1.U }
        }
        inflight := (inflight | Mux(busy && node.a.fire && last, UIntToOH(source, 16), 0.U)) &
          ~Mux(node.d.fire, UIntToOH(node.d.bits.source(3, 0), 16), 0.U)
        sfout_outstanding := PopCount(inflight) + busy.asUInt
        w
      }

      Some(sfout_wire)
    } else {
      None
    }
  // ---- MX_LOAD_SCALES (funct 27): 8-byte DRAM Gets -> scale-mem write beats; sel 1 = weight, 0 = act ----
  val scale_loader_busy = WireDefault(false.B)
  val sc_lay_v = RegInit(false.B)   // the active scale load's own layout (loop loads), for the scale-mem writes
  val sc_lay_q = RegInit(false.B)
  val scale_loader_landed = WireDefault(VecInit(Seq.fill(4)(true.B)))
  val scale_loader_ready = WireDefault(VecInit(Seq.fill(4)(true.B)))
  val scale_cfg_evt = WireDefault(0.U.asTypeOf(Valid(UInt(3.W))))   // from ex_controller
  val lut_half_ready = WireDefault(VecInit(Seq.fill(4)(false.B)))   // Cat(weight, half): LUT half LOADED and landed
  val lut_cfg_evt = WireDefault(0.U.asTypeOf(Valid(UInt(4.W))))   // Cat(w halved, a halved, w half, a half)
  val half_busy = WireDefault(VecInit(Seq.fill(4)(false.B)))         // Cat(weight, half) still used by in-flight work
  // Cat(weight, half): the config at the head of the execute queue waits for this half to be loaded
  val scale_wanted = WireDefault(VecInit(Seq.fill(4)(false.B)))
  val lut_wanted = WireDefault(VecInit(Seq.fill(4)(false.B)))
  val (scale_loader_w, scale_loader_act, scale_loader_start) = if (outer.config.use_mx_scaling) {
    val s = outer.config.scale_mem.get
    val (gnode, gedge) = outer.mx_scale_loader_client.get.out.head
    val beatBytes = gnode.params.dataBits / 8
    val nLanes    = math.max(beatBytes / 8, 1)
    val laneW     = log2Ceil(nLanes)

    val start = Wire(Decoupled(new Bundle {
      val addr  = UInt(coreMaxAddrBits.W)
      val len   = UInt(32.W)   // bytes per row (1-D: total bytes)
      val sel   = Bool()       // 1 = weight, 0 = activation
      val dest  = UInt(13.W)   // scale-mem byte offset of the first word (8B-aligned)
      val rows  = UInt(8.W)    // 0 or 1 = 1-D
      val pitch = UInt(24.W)   // DRAM bytes between rows (0 = contiguous)
      val gated = Bool()       // loop-managed: start only once the target half is FREE
      val lay_v = Bool()       // the load's own scale layout (from its mode tag)
      val lay_q = Bool()       // quad (32-wide) layout
    }))
    start.valid := false.B
    start.bits  := DontCare
    // Queue so loads issued by the loop unit never block the command stream behind a busy loader.
    val start_q = Queue(start, 4)

    val w_out   = Wire(Decoupled(new ScalingFactorWriteReq(s.addrBits - 1, 8 * 8)))
    val act_out = Wire(Decoupled(new ScalingFactorWriteReq(s.addrBits - 1, 8 * 8)))

    // up to nSlots aligned Gets in flight; a per-slot reorder buffer retires words in address order, one per cycle
    val nSlots    = outer.mx_scale_loader_slots
    val lineWords = 8
    require(isPow2(nSlots))
    val slotW     = log2Ceil(nSlots)

    val sIdle :: sRun :: Nil = Enum(2)
    val state      = RegInit(sIdle)
    val cur_addr   = Reg(UInt(coreMaxAddrBits.W))
    val bytes_left = Reg(UInt(32.W))   // left in the current row
    val row_base   = Reg(UInt(coreMaxAddrBits.W))
    val row_len    = Reg(UInt(32.W))
    val row_step   = Reg(UInt(32.W))
    val rows_left  = Reg(UInt(8.W))    // rows after the current one
    val sel_r      = Reg(Bool())
    val out_word   = Reg(UInt(29.W))   // next scale-mem word (retire order)

    val s_valid  = RegInit(VecInit(Seq.fill(nSlots)(false.B)))
    val s_done   = Reg(Vec(nSlots, Bool()))
    val s_nwords = Reg(Vec(nSlots, UInt(4.W)))
    val s_beats  = Reg(Vec(nSlots, UInt(4.W)))   // D beats expected
    val s_got    = Reg(Vec(nSlots, UInt(4.W)))   // D beats received
    val s_laneo  = Reg(Vec(nSlots, UInt(3.W)))   // lane of word 0 in beat 0 (sub-beat Gets)
    val s_data   = Reg(Vec(nSlots, Vec(lineWords, UInt(64.W))))
    val tail     = RegInit(0.U(slotW.W))   // next slot to allocate
    val head     = RegInit(0.U(slotW.W))   // next slot to retire
    val rw       = RegInit(0.U(3.W))       // word within the head slot

    // half state (sel*2 + half): FREE -load-> LOADED -managed config-> INUSE -other half selected, ex drained-> FREE
    val hFree :: hLoaded :: hInUse :: Nil = Enum(3)
    val hstate = RegInit(VecInit(Seq.fill(4)(hFree)))
    val sq = start_q.bits
    val sq_x = Cat(sq.sel, sq.dest(12))
    // A gated load fetches at once (into the slot ring) and only retires into its half once that half is FREE
    start_q.ready := state === sIdle
    val wait_free = RegInit(false.B)
    val cur_sx    = Reg(UInt(2.W))
    assert(!start_q.fire || (sq.addr(2, 0) === 0.U && sq.pitch(2, 0) === 0.U && sq.dest(2, 0) === 0.U),
      "MX scale loader: address, pitch and dest must be 8B-aligned")
    when (start_q.fire) {
      val len8 = Cat(sq.len(31, 3), 0.U(3.W))
      cur_addr   := sq.addr
      row_base   := sq.addr
      bytes_left := len8
      row_len    := len8
      row_step   := Mux(sq.pitch === 0.U, len8, sq.pitch)
      rows_left  := Mux(sq.rows === 0.U, 0.U, sq.rows - 1.U)
      sel_r      := sq.sel
      out_word   := sq.dest >> 3
      state      := sRun
      wait_free  := sq.gated
      cur_sx     := sq_x
      sc_lay_v   := sq.lay_v
      sc_lay_q   := sq.lay_q
    }
    // Next row (a 1-cycle bubble per row).
    when (state === sRun && bytes_left === 0.U && rows_left =/= 0.U) {
      cur_addr   := row_base + row_step
      row_base   := row_base + row_step
      bytes_left := row_len
      rows_left  := rows_left - 1.U
    }

    // largest aligned size (64/32/16/8B) that fits, capped at CacheBlockBytes
    val sizes     = Seq(64, 32, 16, 8).filter(_ <= p(CacheBlockBytes))
    require(sizes.nonEmpty, "MX scale loader: CacheBlockBytes must be >= 8")
    val fits      = sizes.map(sz => cur_addr(log2Ceil(sz) - 1, 0) === 0.U && bytes_left >= sz.U)
    val issue_lg  = PriorityMux(fits, sizes.map(sz => log2Ceil(sz).U(3.W)))
    val issue_b   = 1.U(7.W) << issue_lg
    gnode.a.valid := state === sRun && bytes_left =/= 0.U && !s_valid(tail)
    gnode.a.bits  := gedge.Get(fromSource = tail, toAddress = cur_addr, lgSize = issue_lg)._2
    when (gnode.a.fire) {
      s_valid(tail)  := true.B
      s_done(tail)   := false.B
      s_got(tail)    := 0.U
      s_nwords(tail) := issue_b >> 3
      s_beats(tail)  := Mux(issue_b > beatBytes.U, issue_b >> log2Ceil(beatBytes), 1.U)
      s_laneo(tail)  := (if (nLanes > 1) cur_addr(log2Ceil(beatBytes) - 1, 3) else 0.U)
      tail           := tail + 1.U
      cur_addr       := cur_addr + issue_b
      bytes_left     := bytes_left - issue_b
    }

    // Response: drop each 64-bit lane into its slot word (word w sits at lane (w + laneo) of beat (w + laneo)/nLanes).
    gnode.d.ready := true.B
    val d_slot    = gnode.d.bits.source(slotW - 1, 0)
    val dataLanes = gnode.d.bits.data.asTypeOf(Vec(nLanes, UInt(64.W)))
    when (gnode.d.fire) {
      for (w <- 0 until lineWords) {
        val pos  = w.U(4.W) +& s_laneo(d_slot)
        val beat = if (laneW > 0) pos >> laneW else pos
        val lane = if (laneW > 0) pos(laneW - 1, 0) else 0.U
        when (beat === s_got(d_slot) && w.U < s_nwords(d_slot)) {
          s_data(d_slot)(w) := dataLanes(lane)
        }
      }
      s_got(d_slot) := s_got(d_slot) + 1.U
      when (s_got(d_slot) + 1.U === s_beats(d_slot)) { s_done(d_slot) := true.B }
    }

    // Retire in address order from the head slot.
    val head_rdy = s_valid(head) && s_done(head) && !wait_free
    w_out.valid       := head_rdy && sel_r
    act_out.valid     := head_rdy && !sel_r
    w_out.bits.addr   := out_word << 3
    act_out.bits.addr := out_word << 3
    w_out.bits.data   := s_data(head)(rw)
    act_out.bits.data := s_data(head)(rw)
    when (Mux(sel_r, w_out.fire, act_out.fire)) {
      out_word := out_word + 1.U
      when (rw === s_nwords(head) - 1.U) {
        s_valid(head) := false.B
        head          := head + 1.U
        rw            := 0.U
      } .otherwise {
        rw := rw + 1.U
      }
    }


    scale_loader_busy := state =/= sIdle || start_q.valid

    // pending(sel*2 + half): loads enqueued but not retired (landed = 0); gated loads count from their claim, else
    // they would stall the half's previous user (deadlock)
    val pending = RegInit(VecInit(Seq.fill(4)(0.U(3.W))))
    val half_r  = Reg(Bool())
    when (start_q.fire) { half_r := sq.dest(12) }
    val done_now = state === sRun && !wait_free && bytes_left === 0.U && rows_left === 0.U && !s_valid.asUInt.orR
    when (done_now) { state := sIdle }
    when (wait_free && hstate(cur_sx) === hFree) { wait_free := false.B }
    for (x <- 0 until 4) {
      val inc = (start.fire && !start.bits.gated && Cat(start.bits.sel, start.bits.dest(12)) === x.U) ||
                (wait_free && cur_sx === x.U && hstate(x) === hFree)
      val dec = done_now && Cat(sel_r, half_r) === x.U
      pending(x) := pending(x) + inc.asUInt - dec.asUInt
      scale_loader_landed(x) := pending(x) === 0.U
      scale_loader_ready(x)  := pending(x) === 0.U && hstate(x) === hLoaded
      // config: selected half -> INUSE (managed); the sel's other half -> FREE (unmanaged configs free too)
      val cfg_half = scale_cfg_evt.bits(x / 2)
      val retire = RegInit(false.B)   // deselected; FREE once no in-flight compute reads it
      when (scale_cfg_evt.valid) {
        when (cfg_half === (x % 2 == 1).B) {
          when (scale_cfg_evt.bits(2)) { hstate(x) := hInUse }
          retire := false.B
        } .elsewhen (hstate(x) === hInUse) {
          retire := true.B
        }
      } .elsewhen (retire && !half_busy(x)) {
        hstate(x) := hFree
        retire := false.B
      } .elsewhen (scale_wanted(x) && wait_free && cur_sx === x.U && hstate(x) === hInUse && !half_busy(x)) {
        // Two managed configs in a row select this half: no config in between frees it, and its last user is done
        hstate(x) := hFree
      }
      when (wait_free && cur_sx === x.U && hstate(x) === hFree) { hstate(x) := hLoaded }
    }
    (Some(w_out), Some(act_out), Some(start))
  } else (None, None, None)

  // ---- MX_LOAD_LUT (funct 29): DRAM Gets -> one lutN_write fire; sel 0 = weight, 1 = act-in, 2 = act-out ----
  val lut_loader_busy = WireDefault(false.B)

  // mx_flex_scales: block-scale formats set by MX_SCALE_FMT; reset = E8M0 everywhere
  val mx_scale_fmt = Option.when(outer.config.mx_flex_scales)(RegInit(0.U.asTypeOf(new MxScaleFmtCfg)))
  mx_scale_fmt.foreach { r =>
    spad.module.io.scale_fmt.get := r
    mx_requantizer.foreach(_.flex_io.get := r)
  }

  // Runtime LUT-usage flag: MX_LOAD_LUT sets it, MX_LUT_DISABLE clears it, default off. A load that a loop issues for its
  // own codebooks leaves it alone: it runs ahead of older stores, which would switch from E4M3 to codebook output. Its
  // codebooks are for operands only, and the loop's CONFIG_SCALE_MEM turns those on in order.
  val mx_lut_en = RegInit(false.B)
  ex_controller.io.lut_en := mx_lut_en
  // Per-operand LUT-usage (MX_LOAD_LUT sel: 1=act, 0=weight): each operand's single-vs-quad, vs global.
  val mx_lut_a_en = RegInit(false.B)
  val mx_lut_b_en = RegInit(false.B)
  ex_controller.io.act_lut_en := mx_lut_a_en
  ex_controller.io.weight_lut_en := mx_lut_b_en

  // E4M3-quad build: E4M3 operands go through the LUT deproject (4-bit -> 2x8b) when lut_en is set
  private def isE4M3Lane(t: Any): Boolean = t match {
    case mf: MxFloat => mf.sigWidth >= 4 && mf.expWidth < 5
    case _ => false
  }
  val e4m3QuadThroughput = has_quant_lut && (isE4M3Lane(outer.config.spatialArrayInputType) ||
    isE4M3Lane(outer.config.spatialArrayWeightType))

  val (lut_out, lut_out_sel, lut_loader_start) = if (outer.config.use_mx_scaling && has_quant_lut) {
    val (gnode, gedge) = outer.mx_lut_loader_client.get.out.head
    val beatBytes = gnode.params.dataBits / 8
    val nLanes    = math.max(beatBytes / 8, 1)
    val laneRegW  = if (nLanes > 1) log2Ceil(nLanes) else 1
    // sized for the largest table set (weight may hold more codebooks than act-in / act-out); a port takes its first ones
    val numEntries = outer.config.lut.get.numEntries.max
    val numBits    = outer.config.lut.get.numBits.max
    val bufWords  = (numEntries * numBits + 63) / 64   // 6144/64 = 96

    val start = Wire(Decoupled(new Bundle {
      val addr = UInt(coreMaxAddrBits.W)
      val num  = UInt(32.W)   // num_luts
      val sel  = UInt(2.W)    // 0=B/weight, 1=A/act-in, 2=C/act-out
      val entry_bits = UInt(6.W)   // DRAM codebook entry width (datatype): FP6/E2M3=6, E5M2=8
      val half_mode = Bool()       // write one half of the cache (loop-managed act-in codebooks)
      val half = UInt(1.W)
      val gated = Bool()           // loop-managed: start only once that half is FREE
    }))
    start.valid := false.B
    start.bits  := DontCare

    val out = Wire(Decoupled(new QuantLutWriteBundle(numEntries, numBits)))
    out.valid := false.B
    out.bits  := DontCare
    val sel_out = Wire(UInt(2.W))   // the firing context's port

    // up to nSlots single-beat Gets in flight; each response writes at the word index saved for its source
    val nSlots    = outer.mx_lut_loader_slots
    val slotW     = log2Ceil(nSlots)
    val wordW     = log2Ceil(bufWords + 1)
    val sizes     = Seq(64, 32, 16, 8).filter(sz => sz <= beatBytes && sz <= p(CacheBlockBytes))
    require(sizes.nonEmpty, "MX LUT loader: bus beat and CacheBlockBytes must be >= 8")
    val halfWords = bufWords / 2
    require(2 * halfWords == bufWords, "MX LUT loader: buffer must split into two contexts")

    val buffer     = Reg(Vec(bufWords, UInt(64.W)))
    val s_busy     = RegInit(VecInit(Seq.fill(nSlots)(false.B)))
    val s_word     = Reg(Vec(nSlots, UInt(wordW.W)))           // first buffer word of the Get
    val s_nw       = Reg(Vec(nSlots, UInt(log2Ceil(nLanes + 1).W)))   // words in the Get
    val s_laneo    = Reg(Vec(nSlots, UInt(laneRegW.W)))        // its first lane within the beat
    val s_ctx      = Reg(Vec(nSlots, UInt(1.W)))               // its load context

    gnode.a.valid := false.B
    gnode.a.bits  := DontCare
    gnode.d.ready := false.B

    // start queue: a gated load waits here for its half without blocking commands. Half state (Cat(weight, half)):
    // FREE -load-> LOADED -rs2[20] config-> INUSE -other half / not LUT-managed, ex drained-> FREE
    val start_q = Queue(start, 4)
    val lq      = start_q.bits
    val hFree :: hLoaded :: hInUse :: Nil = Enum(3)
    val lstate  = RegInit(VecInit(Seq.fill(4)(hFree)))
    val lpend   = RegInit(VecInit(Seq.fill(4)(0.U(3.W))))

    // two load contexts (half_mode: half the buffer each; full: all of it), allocated and written in command order
    val c_valid = RegInit(VecInit(Seq.fill(2)(false.B)))
    val c_full  = Reg(Vec(2, Bool()))
    val c_num   = Reg(Vec(2, UInt(wordW.W)))
    val c_got   = Reg(Vec(2, UInt(wordW.W)))
    val c_sel   = Reg(Vec(2, UInt(2.W)))
    val c_eb    = Reg(Vec(2, UInt(6.W)))
    val c_hm    = Reg(Vec(2, Bool()))
    val c_h     = Reg(Vec(2, UInt(1.W)))
    val c_g     = Reg(Vec(2, Bool()))
    val c_wait  = RegInit(VecInit(Seq.fill(2)(false.B)))   // gated: not yet holding its half (FREE -> LOADED)
    val alloc   = RegInit(0.U(1.W))   // next context to allocate
    val fptr    = RegInit(0.U(1.W))   // next context to write (oldest)
    val f_x     = Cat(c_sel(fptr) === 0.U, c_h(fptr))
    sel_out := c_sel(fptr)

    // Issue side: one load's Gets at a time, the next load starts as soon as this one's are all sent
    val iss_busy   = RegInit(false.B)
    val iss_ctx    = Reg(UInt(1.W))
    val base       = Reg(UInt(coreMaxAddrBits.W))
    val iss_num    = Reg(UInt(wordW.W))
    val iss_base   = Reg(UInt(wordW.W))   // context's first buffer word
    val issue_word = Reg(UInt(wordW.W))   // next word to request

    val lq_words = ((lq.num * (lq.entry_bits << 1).asUInt) + 7.U) >> 3   // native DRAM codebooks -> u64 words
    val can_alloc = Mux(lq.half_mode, !c_valid(alloc) && !(c_valid(~alloc) && c_full(~alloc)), !c_valid.asUInt.orR)
    start_q.ready := !iss_busy && can_alloc
    assert(!start_q.fire || !lq.gated || (lq.sel <= 1.U && lq.half_mode), "MX LUT loader: gated loads are act-in / weight halves")
    assert(!start_q.fire || !lq.half_mode || lq_words <= halfWords.U, "MX LUT loader: a half load exceeds its context")
    assert(!start_q.fire || lq.half_mode || lq_words <= bufWords.U, "MX LUT loader: a full load exceeds the LUT buffer")
    when (start_q.fire && lq.num =/= 0.U) {
      c_valid(alloc) := true.B
      c_full(alloc)  := !lq.half_mode
      c_num(alloc)   := lq_words
      c_got(alloc)   := 0.U
      c_sel(alloc)   := lq.sel
      c_eb(alloc)    := lq.entry_bits
      c_hm(alloc)    := lq.half_mode
      c_h(alloc)     := lq.half
      c_g(alloc)     := lq.gated
      c_wait(alloc)  := lq.gated
      iss_busy   := true.B
      iss_ctx    := alloc
      base       := lq.addr
      iss_num    := lq_words
      iss_base   := Mux(lq.half_mode, alloc * halfWords.U, 0.U)
      issue_word := 0.U
      alloc      := ~alloc
    }
    // the oldest context claims its half once FREE (in order, so two loads never claim the same half)
    when (c_valid(fptr) && c_wait(fptr) && lstate(f_x) === hFree) { lstate(f_x) := hLoaded; c_wait(fptr) := false.B }
    for (x <- 0 until 4) {
      val (w, h) = (x / 2, x % 2)
      // pending from the claim, not the dequeue, so a queued load never holds its half's current user
      val inc = c_valid(fptr) && c_wait(fptr) && lstate(f_x) === hFree && f_x === x.U
      val dec = out.fire && c_g(fptr) && f_x === x.U
      lpend(x) := lpend(x) + inc.asUInt - dec.asUInt
      lut_half_ready(x) := lpend(x) === 0.U && lstate(x) === hLoaded
      // config: this memory's selected half -> INUSE; its other half -> FREE (also on a config not managing it)
      val halved = lut_cfg_evt.bits(2 + w)
      val sel_h  = lut_cfg_evt.bits(w)
      val retire = RegInit(false.B)   // deselected; FREE once no in-flight read uses it
      when (lut_cfg_evt.valid) {
        when (halved && sel_h === h.U) {
          when (lstate(x) === hLoaded) { lstate(x) := hInUse }
          retire := false.B
        } .elsewhen (lstate(x) === hInUse) {
          retire := true.B
        }
      } .elsewhen (retire && !half_busy(x)) {
        lstate(x) := hFree
        retire := false.B
      } .elsewhen (lut_wanted(x) && c_valid(fptr) && c_wait(fptr) && f_x === x.U && lstate(x) === hInUse && !half_busy(x)) {
        lstate(x) := hFree   // as for the scale halves
      }
    }

    val get_addr  = base + (issue_word << 3)
    val left_b    = (iss_num - issue_word) << 3
    val fits      = sizes.map(sz => get_addr(log2Ceil(sz) - 1, 0) === 0.U && left_b >= sz.U)
    val issue_lg  = PriorityMux(fits, sizes.map(sz => log2Ceil(sz).U(3.W)))
    val issue_nw  = (1.U(7.W) << issue_lg) >> 3
    val free      = ~s_busy.asUInt
    val slot      = PriorityEncoder(free)
    gnode.a.valid := iss_busy && issue_word =/= iss_num && free.orR
    gnode.a.bits  := gedge.Get(fromSource = slot, toAddress = get_addr, lgSize = issue_lg)._2
    when (gnode.a.fire) {
      s_busy(slot)  := true.B
      s_word(slot)  := iss_base + issue_word
      s_nw(slot)    := issue_nw
      s_laneo(slot) := (if (nLanes > 1) get_addr(log2Ceil(beatBytes) - 1, 3) else 0.U)
      s_ctx(slot)   := iss_ctx
      issue_word    := issue_word + issue_nw
      when (issue_word + issue_nw === iss_num) { iss_busy := false.B }
    }

    val dataLanes = gnode.d.bits.data.asTypeOf(Vec(nLanes, UInt(64.W)))
    val d_slot    = if (nSlots > 1) gnode.d.bits.source(slotW - 1, 0) else 0.U
    gnode.d.ready := true.B   // responses land in their context's buffer words
    when (gnode.d.fire) {
      for (w <- 0 until nLanes) {
        when (w.U < s_nw(d_slot)) {
          buffer(s_word(d_slot) + w.U) := (if (nLanes > 1) dataLanes(s_laneo(d_slot) + w.U) else dataLanes(0))
        }
      }
      s_busy(d_slot) := false.B
      c_got(s_ctx(d_slot)) := c_got(s_ctx(d_slot)) + s_nw(d_slot)
    }

    // unpack 16 entries per table into the LUT slots, low-aligning narrow formats
    val rdataW  = numBits / 16
    // the firing context's buffer region (context 1 = upper half, shifted down; half_mode reads the first half)
    val bufBits = Mux(!c_full(fptr) && fptr === 1.U,
      Cat(0.U((halfWords * 64).W), buffer.asUInt(bufWords * 64 - 1, halfWords * 64)), buffer.asUInt)
    def buildTables(ew: Int): UInt =
      Cat((0 until numEntries).reverse.map { t =>
        Cat((0 until 16).reverse.map { e =>
          val lo = t * (ew * 16) + e * ew
          bufBits(lo + ew - 1, lo).pad(rdataW)
        })
      })
    out.valid     := c_valid(fptr) && c_got(fptr) === c_num(fptr) && !c_wait(fptr)
    out.bits.data := (if (rdataW >= 8) Mux(c_eb(fptr) === 8.U, buildTables(8), buildTables(6))
                      else buildTables(rdataW)).asTypeOf(Vec(numEntries, UInt(numBits.W)))
    out.bits.entry_bits := c_eb(fptr)
    out.bits.half_mode  := c_hm(fptr)
    out.bits.half       := c_h(fptr)
    when (out.fire) { c_valid(fptr) := false.B; fptr := ~fptr }

    lut_loader_busy := c_valid.asUInt.orR || iss_busy || start_q.valid
    (Some(out), Some(sel_out), Some(start))
  } else (None, None, None)

  if (outer.config.use_mx_scaling) {
    // scale-mem write source is the funct-27 DMA loader (idle -> valid=false, no spurious writes).
    spad.module.io.scale_mem_write_w.get   <> scale_loader_w.get
    spad.module.io.scale_wr_layout_w.get.valid := sc_lay_v
    spad.module.io.scale_wr_layout_w.get.bits  := sc_lay_q
    // act-scale write port: the requantizer's transposed flush while it has data, else the funct-27 loader
    locally {
      val sc_act_dst = spad.module.io.scale_mem_write_act.get
      val sc_act_res = mx_requantizer.get.io.scaleMem_write_act_resident
      val sc_act_ld  = scale_loader_act.get
      // valid only during a resident flush (matmul: CONFIG_SCALE_MEM resident bit; SPAD_REQUANT: its own bit)
      spad.module.io.scale_wr_layout_act.get.valid := sc_lay_v && !sc_act_res.valid
      spad.module.io.scale_wr_layout_act.get.bits  := sc_lay_q
      when (sc_act_res.valid) {
        sc_act_dst.valid := sc_act_res.valid
        sc_act_dst.bits  := sc_act_res.bits
        sc_act_res.ready := sc_act_dst.ready
        sc_act_ld.ready  := false.B
      } .otherwise {
        sc_act_dst.valid := sc_act_ld.valid
        sc_act_dst.bits  := sc_act_ld.bits
        sc_act_ld.ready  := sc_act_dst.ready
        sc_act_res.ready := false.B
      }
    }
    // LUT write: the funct-29 loader fires the selected port; no ports without a QuantLut
    if (has_quant_lut) {
      val r0 = mx_requantizer.get.io.lut0_write.get
      val r1 = mx_requantizer.get.io.lut1_write.get
      val r2 = mx_requantizer.get.io.lut2_write.get
      Seq((r0, 0), (r1, 1), (r2, 2)).foreach { case (port, n) =>
        port.valid := lut_out.get.valid && (lut_out_sel.get === n.U)
        port.bits.entry_bits := lut_out.get.bits.entry_bits
        port.bits.half_mode  := lut_out.get.bits.half_mode
        port.bits.half       := lut_out.get.bits.half
        port.bits.data       := VecInit(port.bits.data.indices.map(i => lut_out.get.bits.data(i)(port.bits.data(0).getWidth - 1, 0)))
      }
      lut_out.get.ready := Mux(lut_out_sel.get === 0.U, r0.ready,
                           Mux(lut_out_sel.get === 1.U, r1.ready, r2.ready))
    }

    // Output scale factors: a raw port for the radiance tile (mx_io), or the standalone Put client.
    if (outer.config.use_shared_ext_mem) {
      val b = mx_io.get
      b.scale_factor_out                        <> mx_requantizer.get.io.scaleMem_write
    } else {
      mmio_scale_factor_out.get                 <> mx_requantizer.get.io.scaleMem_write
    }

    spad.module.io.enable_MXQuant := ex_controller.io.mx.get.enable_MXQuant
    store_controller.io.enable_wide_spad_write := !ex_controller.io.mx.get.enable_MXQuant

    spad.module.io.act_mx_format := ex_controller.io.mx.get.activation_mx_format_out
    spad.module.io.mx_multi_elem := ex_controller.io.mx.get.mx_multi_elem
    spad.module.io.mx_multi_elem_act := ex_controller.io.mx.get.mx_multi_elem_act
  } else {
    // Non-MX build: drive the (unconditional) MX ports to inert defaults.
    spad.module.io.enable_MXQuant := false.B
    store_controller.io.enable_wide_spad_write := false.B

    spad.module.io.act_mx_format := 0.U
    spad.module.io.mx_multi_elem := false.B
    spad.module.io.mx_multi_elem_act := false.B
  }


  /*
    Execute Controller - Controller - Spad
                            |
                      (MxRequantizer)

    read_projected : receives read request from execute controller (sp_width full)
    sram_read_buffer : buffers the reads from spad (sp_width projected).

    If !mx_sel(bank) then wire sram_read_buffer to read_projected. Otherwise wire
    through mxrequantizer.
   */

  // SPAD_REQUANT sequencer: spad reads share the ex read ports; a per-bank FIFO routes responses back
  val sr = Option.when(spad_requant_en) {
    // rows are storage rows (sp_width_projected, via read_projected), not the wider deprojected mesh rows
    require(outer.config.use_mx_scaling && mx_requantizer.isDefined && Seq(32, 64, 128, 256).contains(sp_width_projected),
      "SPAD_REQUANT needs the MX requantizer and 4-, 8-, 16- or 32-byte spad rows")
    val rqio = mx_requantizer.get.io.mxacc_req
    // blocks per requant beat: 1 (32 lanes, DIM8/16) or 2 (64 lanes, DIM32: the requantizer scales both blocks)
    val bpb = rqio.mx_data_out.bits.quant_mx_data_out.getWidth / 256
    require((bpb == 1 || bpb == 2) && rqio.mx_data_in.bits.full_mx_data_in.getWidth == 512 * bpb,
      "SPAD_REQUANT: a requant beat must be 32 or 64 BF16 in / as many E4M3 codes out")
    Module(new SpadRequant(log2Ceil(sp_banks * sp_bank_entries), log2Ceil(sp_bank_entries), sp_banks, sp_width_projected, 2048, bpb))
  }
  val sr_rd_ready = WireDefault(VecInit(Seq.fill(sp_banks)(false.B)))

  // read assignments

  val spad_read = if (outer.config.use_mx_scaling) {
    val read_projected = Wire(Vec(sp_banks, new ScratchpadReadIO(sp_bank_entries, sp_width_projected)))
    val mx_sel = Wire(Vec(sp_banks, Bool()))
    val sram_read_buffer = Wire(Vec(sp_banks, new ScratchpadReadIO(sp_bank_entries, sp_width)))

    for (b <- 0 until sp_banks) {
      mx_sel(b) := false.B
      // No QuantLut: every read takes the direct path (FP4 / E4M3-single).
      if (has_quant_lut) when(read_projected(b).resp.valid) {
        // Per-operand routing: act reads gate on act fmt, weight/other reads on weight fmt.
        val opfmt = Mux(read_projected(b).resp.bits.read_a,
          ex_controller.io.mx.get.activation_mx_format_out,
          ex_controller.io.mx.get.weight_mx_format_out)
        val walt = Mux(read_projected(b).resp.bits.read_a,
          ex_controller.io.mx.get.mx_fp8_altfmt_out && !ex_controller.io.mx.get.act_fp6_out(1),
          ex_controller.io.mx.get.weight_mx_altfmt_out)
        val oplut = Mux(read_projected(b).resp.bits.read_a, mx_lut_a_en, mx_lut_b_en)
        val tag = read_projected(b).resp.bits.lut_halves
        // ex-issued reads carry their route (decided at issue with the compute's mode); others use the live formats
        mx_sel(b) := Mux(tag(3), tag(2), (opfmt === 1.U) ||
          (opfmt === 0.U && walt) ||
          (e4m3QuadThroughput.B && oplut && opfmt === 0.U && !walt))
      }

      // req to srams
      read_projected(b).req <> sram_read_buffer(b).req
      spad.module.io.srams.read(b).req <> read_projected(b).req

      // resp from srams fp4/8
      read_projected(b).resp.bits.fromDMA := spad.module.io.srams.read(b).resp.bits.fromDMA
      // carry the operand-kind tag (aligned with the read data) to the requantizer/QuantLut
      read_projected(b).resp.bits.read_a := spad.module.io.srams.read(b).resp.bits.read_a
      read_projected(b).resp.bits.read_d := spad.module.io.srams.read(b).resp.bits.read_d
      read_projected(b).resp.bits.lut_halves := spad.module.io.srams.read(b).resp.bits.lut_halves
      read_projected(b).resp.valid := spad.module.io.srams.read(b).resp.valid
      read_projected(b).resp.bits.data := spad.module.io.srams.read(b).resp.bits.data
      spad.module.io.srams.read(b).resp.ready := read_projected(b).resp.ready

      // resp from srams fp6
      mx_requantizer.get.io.spad_deprojected_data(b).req <> DontCare
      mx_requantizer.get.io.spad_projected_data(b).req <> DontCare

      // resp to ex
      val useMxB = mx_requantizer.isDefined.B && !mx_sel(b)

      // FP8 mode: bypass requantizer
      when (useMxB) {
        // direct-path expansion per operand: E4M3 -> low 8 of the lane; FP4 -> low 4 of each half-lane
        val proj = read_projected(b).resp
        val ptag = proj.bits.lut_halves
        // direct FP6 (tagged fmt 0): each byte's low-6 code -> its exact E4M3 byte, then the E4M3-single expansion
        val fp6 = Mux(ptag(3), ptag(11, 10), Mux(proj.bits.read_a,
          ex_controller.io.mx.get.act_fp6_out, ex_controller.io.mx.get.wgt_fp6_out))
        val raw_vec = proj.bits.data.asTypeOf(Vec(outer.config.meshColumns*outer.config.tileColumns, UInt(8.W)))
        val spad_data_vec = if (outer.config.mx_fp6_direct)
          VecInit(raw_vec.map(byte => Mux(fp6(1), Fp6ToE4M3(byte(5, 0), fp6(0)), byte))) else raw_vec
        def expand(laneW: Int, fmt: UInt): UInt = {
          val slotW = laneW / 2
          val out = WireInit(0.U(sp_width.W))
          when(fmt === 0.U) {
            out := VecInit(spad_data_vec.map(_.pad(laneW))).asUInt
          }.elsewhen(fmt === 2.U) {
            out := VecInit(spad_data_vec.map(byte => Cat(byte(7, 4).pad(slotW), byte(3, 0).pad(slotW)))).asUInt
          }
          out
        }
        // ex-issued reads carry their operand fmt (lut_halves[5:4]); others use the live formats
        val padded_data = Mux(proj.bits.read_a,
          expand(outer.config.inputType.getWidth,  Mux(ptag(3), ptag(5, 4), ex_controller.io.mx.get.activation_mx_format_out)),
          expand(outer.config.weightType.getWidth, Mux(ptag(3), ptag(5, 4), ex_controller.io.mx.get.weight_mx_format_out)))
        sram_read_buffer(b).resp.valid := read_projected(b).resp.valid
        sram_read_buffer(b).resp.bits.data := padded_data
        sram_read_buffer(b).resp.bits.fromDMA := read_projected(b).resp.bits.fromDMA
        sram_read_buffer(b).resp.bits.read_a := read_projected(b).resp.bits.read_a
        sram_read_buffer(b).resp.bits.read_d := read_projected(b).resp.bits.read_d
        sram_read_buffer(b).resp.bits.lut_halves := read_projected(b).resp.bits.lut_halves
        read_projected(b).resp.ready := sram_read_buffer(b).resp.ready
        mx_requantizer.get.io.spad_projected_data(b).resp.valid := false.B
        mx_requantizer.get.io.spad_projected_data(b).resp.bits := DontCare
        mx_requantizer.get.io.spad_deprojected_data(b).resp.ready := false.B
      }.otherwise {
        mx_requantizer.get.io.spad_projected_data(b).resp <> read_projected(b).resp
        sram_read_buffer(b).resp <> mx_requantizer.get.io.spad_deprojected_data(b).resp
      }

      // SPAD_REQUANT reads share bank b's port (ex first); `order` remembers who issued each read
      sr.foreach { u =>
        val bankOf = (a: UInt) => if (sp_banks == 1) 0.U else a(log2Ceil(sp_banks * sp_bank_entries) - 1, log2Ceil(sp_bank_entries))
        val order = Module(new Queue(Bool(), 8))   // true = SPAD_REQUANT read
        val pick = u.io.rd_req.valid && bankOf(u.io.rd_req.bits) === b.U && !sram_read_buffer(b).req.valid
        when (pick) {
          read_projected(b).req.valid := true.B
          read_projected(b).req.bits := DontCare
          read_projected(b).req.bits.addr := u.io.rd_req.bits(log2Ceil(sp_bank_entries) - 1, 0)
          read_projected(b).req.bits.fromDMA := false.B
          read_projected(b).req.bits.read_a := false.B
          read_projected(b).req.bits.read_d := false.B
          read_projected(b).req.bits.lut_halves := 0.U
        }
        when (!order.io.enq.ready) {
          read_projected(b).req.valid := false.B
          sram_read_buffer(b).req.ready := false.B
        }
        order.io.enq.valid := read_projected(b).req.fire
        order.io.enq.bits := pick
        sr_rd_ready(b) := pick && read_projected(b).req.ready && order.io.enq.ready
        val toSr = order.io.deq.valid && order.io.deq.bits
        u.io.rd_resp(b).valid := toSr && read_projected(b).resp.valid
        u.io.rd_resp(b).bits := read_projected(b).resp.bits.data
        when (toSr) {
          sram_read_buffer(b).resp.valid := false.B
          read_projected(b).resp.ready := u.io.rd_resp(b).ready
        }
        order.io.deq.ready := read_projected(b).resp.fire
        assert(!read_projected(b).resp.valid || order.io.deq.valid, "spad read response with no recorded request")
      }
    }
    sr.foreach(_.io.rd_req.ready := sr_rd_ready.asUInt.orR)
    sram_read_buffer
  } else {
    spad.module.io.srams.read
  }


  /*
  //=========================================================================
  // Frontends: Incoming commands and ROB
  //=========================================================================

  // forward cmd to correct frontend. if the rob is busy, do not forward new
  // commands to tiler, and vice versa
  val is_cisc_mode = RegInit(false.B)

  val raw_cmd = Queue(io.cmd)
  val funct = raw_cmd.bits.inst.funct

  val is_cisc_funct = (funct === CISC_CONFIG) ||
                      (funct === ADDR_AB) ||
                      (funct === ADDR_CD) ||
                      (funct === SIZE_MN) ||
                      (funct === SIZE_K) ||
                      (funct === RPT_BIAS) ||
                      (funct === RESET) ||
                      (funct === COMPUTE_CISC)

  val raw_cisc_cmd = WireInit(raw_cmd)
  val raw_risc_cmd = WireInit(raw_cmd)
  raw_cisc_cmd.valid := false.B
  raw_risc_cmd.valid := false.B
  raw_cmd.ready := false.B

  //-------------------------------------------------------------------------
  // cisc
  val cmd_fsm = CmdFSM(outer.config)
  cmd_fsm.io.cmd <> raw_cisc_cmd
  val tiler = TilerController(outer.config)
  tiler.io.cmd_in <> cmd_fsm.io.tiler

  //-------------------------------------------------------------------------
  // risc
  val unrolled_cmd = LoopUnroller(raw_risc_cmd, outer.config.meshRows * outer.config.tileRows)
  */

  val reservation_station = withClock (gated_clock) { Module(new ReservationStation(outer.config, new GemminiCmd(reservation_station_entries, outer.config.use_mx_scaling))) }
  counters.io.event_io.collect(reservation_station.io.counter)

  when (io.cmd.valid && io.cmd.bits.inst.funct === CLKGATE_EN && !io.busy) {
    clock_en_reg := io.cmd.bits.rs1(0)
  }

  val raw_cmd_q = Module(new Queue(new GemminiCmd(reservation_station_entries, outer.config.use_mx_scaling), entries = outer.config.cmd_queue_entries))
  // QUEUE_FREE: answered here even when raw_cmd_q is full (never enqueued)
  val is_qfree = io.cmd.bits.inst.funct === QUEUE_FREE
  val qfree_resp = Module(new Queue(new RoCCResponse, 1))
  qfree_resp.io.enq.valid := io.cmd.valid && is_qfree
  qfree_resp.io.enq.bits.rd := io.cmd.bits.inst.rd
  qfree_resp.io.enq.bits.data := outer.config.cmd_queue_entries.U - raw_cmd_q.io.count
  val resp_arb = Module(new Arbiter(new RoCCResponse, 2))
  resp_arb.io.in(0) <> counters.io.out  // counter access commands commit immediately
  resp_arb.io.in(1) <> qfree_resp.io.deq
  io.resp <> resp_arb.io.out
  raw_cmd_q.io.enq.valid := io.cmd.valid && !is_qfree
  io.cmd.ready := Mux(is_qfree, qfree_resp.io.enq.ready, raw_cmd_q.io.enq.ready)
  raw_cmd_q.io.enq.bits.cmd := io.cmd.bits
  raw_cmd_q.io.enq.bits.rob_id := DontCare
  raw_cmd_q.io.enq.bits.from_conv_fsm := false.B
  raw_cmd_q.io.enq.bits.from_matmul_fsm := false.B

  // front mode tagger: config_ex / flat MX_LOAD_LUT / MX_LUT_DISABLE in program order; every command carries the result
  val fm_fmt_a = RegInit(0.U(2.W)); val fm_alt_a = RegInit(false.B); val fm_lut_a = RegInit(false.B)
  val fm_fmt_w = RegInit(0.U(2.W)); val fm_alt_w = RegInit(false.B); val fm_lut_w = RegInit(false.B)
  val fm_fmt_a_n = WireDefault(fm_fmt_a); val fm_alt_a_n = WireDefault(fm_alt_a); val fm_lut_a_n = WireDefault(fm_lut_a)
  val fm_fmt_w_n = WireDefault(fm_fmt_w); val fm_alt_w_n = WireDefault(fm_alt_w); val fm_lut_w_n = WireDefault(fm_lut_w)
  val fm_ul = RegInit(false.B); val fm_ul_n = WireDefault(fm_ul)   // config_ex uselut (FP6: LUT vs direct)
  if (outer.config.use_mx_scaling) {
    val fc = io.cmd.bits
    val cx = fc.rs1.asTypeOf(new ConfigExRs1(acc_scale_t_bits))
    when (fc.inst.funct === CONFIG_CMD && fc.rs1(1, 0) === CONFIG_EX && !cx.set_only_strides) {
      fm_fmt_a_n := cx.activation_mx_format; fm_alt_a_n := cx.mx_fp8_altfmt.asBool
      fm_fmt_w_n := cx.weight_mx_format; fm_alt_w_n := (cx.mx_fp8_altfmt ^ cx.weight_altfmt_diff).asBool
      fm_ul_n := cx.uselut.asBool
    }
    when (fc.inst.funct === MX_LOAD_LUT && !fc.rs2(42) && has_quant_lut.B) {
      when (fc.rs2(33, 32) === 1.U) { fm_lut_a_n := true.B }
      when (fc.rs2(33, 32) === 0.U) { fm_lut_w_n := true.B }
    }
    when (fc.inst.funct === MX_LUT_DISABLE) { fm_lut_a_n := false.B; fm_lut_w_n := false.B }
    when (raw_cmd_q.io.enq.fire) {
      fm_fmt_a := fm_fmt_a_n; fm_alt_a := fm_alt_a_n; fm_lut_a := fm_lut_a_n
      fm_fmt_w := fm_fmt_w_n; fm_alt_w := fm_alt_w_n; fm_lut_w := fm_lut_w_n
      fm_ul := fm_ul_n
    }
  }
  // direct FP6 rides the E4M3-single path everywhere downstream; only the read expansion sees act_fp6/wgt_fp6
  val fm_d_a = outer.config.mx_fp6_direct.B && MxCmdMode.fp6Direct(fm_fmt_a_n, fm_ul_n)
  val fm_d_w = outer.config.mx_fp6_direct.B && MxCmdMode.fp6Direct(fm_fmt_w_n, fm_ul_n)
  raw_cmd_q.io.enq.bits.mx.foreach { m =>
    m.act := Mux(fm_d_a, 0.U, MxCmdMode.code(fm_fmt_a_n, fm_alt_a_n, fm_lut_a_n && e4m3QuadThroughput.B))
    m.wgt := Mux(fm_d_w, 0.U, MxCmdMode.code(fm_fmt_w_n, fm_alt_w_n, fm_lut_w_n && e4m3QuadThroughput.B))
    m.act_fp6 := Cat(fm_d_a, fm_d_a && fm_alt_a_n)
    m.wgt_fp6 := Cat(fm_d_w, fm_d_w && fm_alt_w_n)
    m.shared := false.B
    m.slot := 0.U
    m.st_cfg := 0.U   // set at the head of raw_cmd_q
  }

  // MX: program order between stores and the execute-side configs they read.
  // The store path (StoreController, Scratchpad, AccumulatorScale, MxRequantizer) reads the output format and the
  // requantizer's scale-output state from the ExecuteController when the data passes, not from the store command. So a
  // config that changes this state must be applied after every older store that reads it has left the store path, and
  // before any younger one enters it. Three places keep that order:
  //  1. Here: a config that loop stores read waits at the head of the command queue while a loop is being unrolled, so
  //     that all older stores are in the reservation station before the config is. Such a config is
  //       - a full config_ex (not strides only), unless it repeats the previous one or the output is BF16 before and
  //         after (the datatype-only switch that overlap_mx_format_switch overlaps with the running loop);
  //       - a CONFIG_SCALE_MEM while the output is requantized (it sets where the requantizer writes the block scales).
  //     Flat stores also take their tile layout from the live state, so they are ordered with every full config_ex that
  //     is not a repeat. With BF16 output the only thing they read of a CONFIG_SCALE_MEM is the J bound, for the row
  //     step in the scratchpad, so just the flat stores into the scratchpad are ordered with it.
  //  2. The reservation station makes younger stores wait for the config, so the stores there that do not wait for it are
  //     the older ones. The config is still issued in order; the ExecuteController applies it once those are complete and
  //     their data has left the store path (cfg_stores_done). Loads and VPU ops behind it go on, computes wait for it.
  //  3. LoopMatmul starts a loop's execute and store units only once an older format switch is applied.
  // Commands from software that take effect when they are dispatched instead of in a queue (MX_LOAD_SCALES, MX_LOAD_LUT,
  // MX_LUT_DISABLE, MX_SCALE_FMT) are not ordered with queued work. Software fences before and after them (after an
  // MX_LOAD_SCALES, a CONFIG_SCALE_MEM with rs2[16] may wait for it instead), and before the first loop that manages its
  // own scales or codebooks if older work still uses ones that software loaded. The loads a loop issues for itself need
  // no fence: they and the loop's config take turns on the two halves.
  // Every wait added here is for older commands. Two waits for younger commands exist besides, and software has to keep
  // other commands out of them:
  //  - A CONFIG_SCALE_MEM with rs2[17] waits for its gated MX_LOAD_SCALES. They come directly in front of it or directly
  //    behind it, without a loop or a fence in between.
  //  - A PRELOAD starts once a second execute command is behind it. Its COMPUTE comes directly behind it: a
  //    CONFIG_SCALE_MEM in between waits for the mesh to empty, and a store of the result waits for the PRELOAD.
  val raw_cmd_head = raw_cmd_q.io.deq
  val raw_cmd = Wire(Decoupled(chiselTypeOf(raw_cmd_head.bits)))
  val loops_unrolling = Wire(Bool())   // driven below, next to io.busy
  val hold_store_cfg = WireDefault(false.B)
  val head_st_cfg = WireDefault(0.U(2.W))   // the head is a config that {every, every flat} store reads
  val fmt_switch_pending = WireDefault(false.B)   // a config_ex that switches the format left the queue and is not applied yet
  if (outer.config.use_mx_scaling && outer.config.mx_ordered_store_configs) {
    val hc = raw_cmd_head.bits.cmd
    val hx = hc.rs1.asTypeOf(new ConfigExRs1(acc_scale_t_bits))
    val head_cfg_ex = hc.inst.funct === CONFIG_CMD && hc.rs1(1, 0) === CONFIG_EX && !hx.set_only_strides
    val head_scale_cfg = hc.inst.funct === CONFIG_SCALE_MEM
    // the last full config_ex in program order (none yet after reset)
    val last_valid = RegInit(false.B)
    val last_rs1 = Reg(UInt(hc.rs1.getWidth.W))
    val last_rs2 = Reg(UInt(hc.rs2.getWidth.W))
    val last_out_bf16 = last_valid && last_rs1.asTypeOf(new ConfigExRs1(acc_scale_t_bits)).output_mx_format === 3.U
    val repeats_last = last_valid && hc.rs1 === last_rs1 && hc.rs2 === last_rs2
    val stays_bf16 = last_out_bf16 && hx.output_mx_format === 3.U
    when (raw_cmd_head.fire && head_cfg_ex) {
      last_valid := true.B
      last_rs1 := hc.rs1
      last_rs2 := hc.rs2
    }
    val head_fmt_switch = head_cfg_ex && !repeats_last && !stays_bf16
    val head_all = head_fmt_switch || (head_scale_cfg && !last_out_bf16)
    head_st_cfg := Cat(head_all, head_cfg_ex && !repeats_last)
    hold_store_cfg := head_all && loops_unrolling
    // Loops behind a format switch: LoopMatmul's execute and store units read the formats from the ExecuteController
    // when a loop starts, so they wait until the switch is applied. Full config_ex commands are applied in the order
    // they leave this queue (LoopConv's own config_ex is strides only), so counting both ends identifies the switch.
    val cfgx_left = RegInit(0.U(8.W))      // full config_ex commands that left the queue
    val cfgx_applied = RegInit(0.U(8.W))   // full config_ex commands the ExecuteController applied
    val switch_seq = Reg(UInt(8.W))        // cfgx_left count of the newest format switch
    val switch_pending = RegInit(false.B)
    val applied = ex_controller.io.mx.get.cfg_ex_applied
    when (applied) {
      cfgx_applied := cfgx_applied + 1.U
      when (cfgx_applied + 1.U === switch_seq) { switch_pending := false.B }
    }
    when (raw_cmd_head.fire && head_cfg_ex) {
      cfgx_left := cfgx_left + 1.U
      when (head_fmt_switch) { switch_pending := true.B; switch_seq := cfgx_left + 1.U }
    }
    fmt_switch_pending := switch_pending
  }
  raw_cmd.valid := raw_cmd_head.valid && !hold_store_cfg
  raw_cmd.bits := raw_cmd_head.bits
  raw_cmd.bits.mx.foreach(_.st_cfg := head_st_cfg)
  raw_cmd_head.ready := raw_cmd.ready && !hold_store_cfg

  val max_lds = reservation_station_entries_ld
  val max_exs = reservation_station_entries_ex
  val max_sts = reservation_station_entries_st
  val (conv_cmd, loop_conv_unroller_busy) = if (has_loop_conv) withClock (gated_clock) { LoopConv(raw_cmd, reservation_station.io.conv_ld_completed, reservation_station.io.conv_st_completed, reservation_station.io.conv_ex_completed,
    meshRows*tileRows, coreMaxAddrBits, reservation_station_entries, max_lds, max_exs, max_sts, sp_banks * sp_bank_entries, acc_banks * acc_bank_entries,
    inputStorageType.getWidth, accType.getWidth, dma_maxbytes,
    new ConfigMvinRs1(mvin_scale_t_bits, block_stride_bits, pixel_repeats_bits), new MvinRs2(mvin_rows_bits, mvin_cols_bits, local_addr_t),
    new ConfigMvoutRs2(acc_scale_t_bits, 32), new MvoutRs2(mvout_rows_bits, mvout_cols_bits, local_addr_t),
    new ConfigExRs1(acc_scale_t_bits), new PreloadRs(mvin_rows_bits, mvin_cols_bits, local_addr_t),
    new PreloadRs(mvout_rows_bits, mvout_cols_bits, local_addr_t),
    new ComputeRs(mvin_rows_bits, mvin_cols_bits, local_addr_t), new ComputeRs(mvin_rows_bits, mvin_cols_bits, local_addr_t),
    has_training_convs, has_max_pool, has_first_layer_optimizations, has_dw_convs) }
  else (raw_cmd, false.B)

  val (loop_cmd, loop_matmul_unroller_busy, loop_completed, loop_matmul) = withClock (gated_clock) { LoopMatmul(if (has_loop_conv) conv_cmd else raw_cmd, reservation_station.io.matmul_ld_completed, reservation_station.io.matmul_st_completed, reservation_station.io.matmul_ex_completed,
    meshRows*tileRows, coreMaxAddrBits, reservation_station_entries, max_lds, max_exs, max_sts, sp_banks * sp_bank_entries, acc_banks * acc_bank_entries,
    inputStorageType.getWidth, accType.getWidth, dma_maxbytes, new MvinRs2(mvin_rows_bits, mvin_cols_bits, local_addr_t),
    new PreloadRs(mvin_rows_bits, mvin_cols_bits, local_addr_t), new PreloadRs(mvout_rows_bits, mvout_cols_bits, local_addr_t),
    new ComputeRs(mvin_rows_bits, mvin_cols_bits, local_addr_t), new ComputeRs(mvin_rows_bits, mvin_cols_bits, local_addr_t),
    new MvoutSpadRs1(32, local_addr_t), new MvoutRs2(mvout_rows_bits, mvout_cols_bits, local_addr_t),
    vec_bypass = has_vpu || spad_requant_en, ld_bypass = use_mx_scaling, use_mx_scaling = use_mx_scaling,
    lut_quad = e4m3QuadThroughput, overlap_switch = overlap_mx_format_switch && use_mx_scaling,
    ordered_configs = use_mx_scaling && outer.config.mx_ordered_store_configs) }

  if (use_mx_scaling) {
    loop_matmul.io.activation_mx_format := ex_controller.io.mx.get.activation_mx_format_out
    loop_matmul.io.mx_multi_elem := ex_controller.io.mx.get.mx_multi_elem
    loop_matmul.io.mx_multi_elem_act := ex_controller.io.mx.get.mx_multi_elem_act
    loop_matmul.io.output_mx_format := ex_controller.io.mx.get.output_MxFormat
    // 8-bit requant codes (E4M3-single / direct FP6) vs 4-bit (FP4, LUT index): what a paired acc row stores as
    loop_matmul.io.out_byte_codes := ex_controller.io.mx.get.output_MxFormat === 0.U &&
      !ex_controller.io.mx.get.lut_en_out && !ex_controller.io.mx.get.out_altfmt_out
    loop_matmul.io.fmt_switch_pending := fmt_switch_pending

    ex_controller.io.mx.get.scale_landed := scale_loader_landed
    ex_controller.io.mx.get.scale_ready  := scale_loader_ready
    scale_cfg_evt := ex_controller.io.mx.get.scale_cfg
    ex_controller.io.mx.get.lut_ready := lut_half_ready
    lut_cfg_evt := ex_controller.io.mx.get.lut_cfg
    half_busy := ex_controller.io.mx.get.half_busy
    scale_wanted := ex_controller.io.mx.get.scale_wanted
    lut_wanted := ex_controller.io.mx.get.lut_wanted
    mx_requantizer.get.io.loop_bound_i := ex_controller.io.mx.get.scaleMemCntl.loop_bound_i
    mx_requantizer.get.io.loop_bound_j := ex_controller.io.mx.get.scaleMemCntl.loop_bound_j
    mx_requantizer.get.io.loop_bound_k := ex_controller.io.mx.get.scaleMemCntl.loop_bound_k
    // single weight: loop_bound_j counts DIM-col tiles (act-quad pairs and, on the universal layout, single x single)
    mx_requantizer.get.io.pair := !ex_controller.io.mx.get.mx_multi_elem
    // single act: rows arrive in pairs (2r, 2r+1 per acc row) over DIM-row tiles
    mx_requantizer.get.io.rows_single_act := !ex_controller.io.mx.get.mx_multi_elem_act

    // act-quad x wei-single stores as quad x quad over col-tile pairs
    val st_pair = ex_controller.io.mx.get.mx_multi_elem_act && !ex_controller.io.mx.get.mx_multi_elem
    // single x single with shared_acc: stored as quad tiles over 2x2 tile groups (both pairings)
    val st_shared = !ex_controller.io.mx.get.mx_multi_elem && !ex_controller.io.mx.get.mx_multi_elem_act
    store_controller.io.loop_bound_j := Mux(st_pair, ex_controller.io.mx.get.loop_bounds.j >> 1, ex_controller.io.mx.get.loop_bounds.j)
    store_controller.io.activation_mx_type := ex_controller.io.mx.get.activation_mx_format_out
    store_controller.io.mx_multi_elem := ex_controller.io.mx.get.mx_multi_elem || st_pair
    // single x quad reads the shared (act-quad) acc layout
    val st_ipair = ex_controller.io.mx.get.mx_multi_elem && !ex_controller.io.mx.get.mx_multi_elem_act
    store_controller.io.mx_multi_elem_act := ex_controller.io.mx.get.mx_multi_elem_act || st_ipair
    store_controller.io.acc_row_pair := st_ipair
    store_controller.io.shared_acc := st_shared
    store_controller.io.output_mx_type := ex_controller.io.mx.get.output_MxFormat

    mx_requantizer.get.io.read_a := ex_controller.io.read_a
    mx_requantizer.get.io.read_d := ex_controller.io.read_d
    mx_requantizer.get.io.scale_mem_counter_reset_flag := ex_controller.io.mx.get.scaleMemCntl.scale_mem_counter_reset_flag

    spad.module.io.scaleMemCntl.foreach { spadCnlt =>
    spadCnlt <> ex_controller.io.mx.get.scaleMemCntl
    }
    spad.module.io.counter_i := loop_matmul.io.counter_i
    spad.module.io.counter_j := loop_matmul.io.counter_j
    spad.module.io.counter_k := loop_matmul.io.counter_k
    spad.module.io.i := loop_matmul.io.i
    spad.module.io.j := loop_matmul.io.j
    spad.module.io.k := loop_matmul.io.k
    spad.module.io.output_mx_format := ex_controller.io.mx.get.output_MxFormat
    spad.module.io.mx_fp8_altfmt := ex_controller.io.mx.get.out_altfmt_out   // output sub-format (direct FP6 masked)
    spad.module.io.mx_lut_en := ex_controller.io.mx.get.lut_en_out
  } else {
    // Non-MX: drive the MX ports to inert defaults
    loop_matmul.io.activation_mx_format := 0.U
    // true = one tile per DIM x DIM acc block (non-MX addressing); false is the E4M3-single 4-tiles-per-group packing
    loop_matmul.io.mx_multi_elem := true.B
    loop_matmul.io.mx_multi_elem_act := false.B
    loop_matmul.io.output_mx_format := 0.U
    loop_matmul.io.out_byte_codes := false.B
    loop_matmul.io.fmt_switch_pending := false.B

    store_controller.io.loop_bound_j := 0.U
    store_controller.io.activation_mx_type := 0.U
    store_controller.io.mx_multi_elem := false.B
    store_controller.io.mx_multi_elem_act := false.B
    store_controller.io.acc_row_pair := false.B
    store_controller.io.shared_acc := false.B
    store_controller.io.output_mx_type := 0.U

    spad.module.io.counter_i := loop_matmul.io.counter_i
    spad.module.io.counter_j := loop_matmul.io.counter_j
    spad.module.io.counter_k := loop_matmul.io.counter_k
    spad.module.io.i := loop_matmul.io.i
    spad.module.io.j := loop_matmul.io.j
    spad.module.io.k := loop_matmul.io.k
    spad.module.io.output_mx_format := 0.U
    spad.module.io.mx_fp8_altfmt := false.B
    spad.module.io.mx_lut_en := false.B
  }
  val unrolled_cmd = Queue(loop_cmd)
  unrolled_cmd.ready := false.B
  // vector-queue space for LoopMatmul's VPU/SPAD_REQUANT bypass, net of those already queued in unrolled_cmd
  def is_vec_funct(f: UInt): Bool = f === VPU_EXEC || f === SPAD_REQUANT
  val vec_in_q = RegInit(0.U(2.W))
  vec_in_q := vec_in_q + (loop_cmd.fire && is_vec_funct(loop_cmd.bits.cmd.inst.funct)).asUInt -
    (unrolled_cmd.fire && is_vec_funct(unrolled_cmd.bits.cmd.inst.funct)).asUInt
  loop_matmul.io.vec_space := reservation_station.io.vec_free > vec_in_q
  // same for loads (mvin / config_ld) passing loops
  def is_ld_cmd(c: RoCCCommand): Bool = c.inst.funct === LOAD_CMD || c.inst.funct === LOAD2_CMD || c.inst.funct === LOAD3_CMD ||
    (c.inst.funct === CONFIG_CMD && c.rs1(1, 0) === CONFIG_LOAD)
  val ld_in_q = RegInit(0.U(2.W))
  ld_in_q := ld_in_q + (loop_cmd.fire && is_ld_cmd(loop_cmd.bits.cmd)).asUInt - (unrolled_cmd.fire && is_ld_cmd(unrolled_cmd.bits.cmd)).asUInt
  loop_matmul.io.ld_space := reservation_station.io.ld_free > ld_in_q
  counters.io.event_io.connectEventSignal(CounterEvent.LOOP_MATMUL_ACTIVE_CYCLES, loop_matmul_unroller_busy)

  // Wire up controllers to ROB
  reservation_station.io.alloc.valid := false.B
  reservation_station.io.alloc.bits := unrolled_cmd.bits

  val completion_io = IO(new Bundle {
    val completed = Output(loop_completed.cloneType)
  })

  completion_io.completed := loop_completed

  // has_loop_retire_counter: loops_retired counts fully retired LOOP_WS in order (all RS entries outstanding at its
  // unroll-done pulse freed and stores drained), so a kernel can poll it over MMIO instead of fencing
  val retire_io = Option.when(has_loop_retire_counter)(IO(new Bundle {
    val loops_retired = Output(UInt(32.W))
  }))
  if (has_loop_retire_counter) {
    val valid_now = reservation_station.io.entry_valid.get
    val alloc_oh = reservation_station.io.alloc_oh.get
    val nE = valid_now.getWidth
    val freed = RegNext(valid_now, 0.U(nE.W)) & ~valid_now   // entries that freed since last cycle

    // commands between the loop unit and the reservation station (unrolled_cmd), counted like vec_in_q above
    val in_q = RegInit(0.U(3.W))
    in_q := in_q + loop_cmd.fire.asUInt - unrolled_cmd.fire.asUInt

    val depth = 8
    val pend_mask = Reg(Vec(depth, UInt(nE.W)))   // entries the loop still waits for
    val pend_cmds = Reg(Vec(depth, UInt(3.W)))    // queued commands still to be folded into pend_mask
    val pend_valid = RegInit(VecInit(Seq.fill(depth)(false.B)))
    val head = RegInit(0.U(log2Ceil(depth).W))
    val tail = RegInit(0.U(log2Ceil(depth).W))
    val retired = RegInit(0.U(32.W))

    val alloc_now = Mux(reservation_station.io.alloc.fire, alloc_oh, 0.U(nE.W))
    for (k <- 0 until depth) {
      val folding = pend_cmds(k) =/= 0.U && unrolled_cmd.fire
      pend_mask(k) := (pend_mask(k) | Mux(folding, alloc_now, 0.U)) & ~freed
      when (folding) { pend_cmds(k) := pend_cmds(k) - 1.U }
    }

    // a loop is unrolled: record what it waits for (a command dequeued this cycle is one of the in_q queued ones)
    val unrolled = loop_completed.asUInt.orR
    assert(PopCount(loop_completed) <= 1.U, "loop retire counter: at most one loop completes per cycle")
    assert(!(unrolled && pend_valid(tail)), "loop retire counter: more than 8 loops unrolled but not retired")
    when (unrolled) {
      pend_valid(tail) := true.B
      pend_mask(tail) := (valid_now | alloc_now) & ~freed
      pend_cmds(tail) := in_q - unrolled_cmd.fire.asUInt
      tail := tail + 1.U
    }

    // retire the oldest loop when nothing it waits for is left and no store data is still on its way out
    val head_done = pend_valid(head) && pend_cmds(head) === 0.U && pend_mask(head) === 0.U &&
      !spad.module.io.store_drain_busy.get
    when (head_done) {
      pend_valid(head) := false.B
      head := head + 1.U
      retired := retired + 1.U
    }
    retire_io.get.loops_retired := retired
  }

  /*
  //-------------------------------------------------------------------------
  // finish muxing control signals to rob (risc) or tiler (cisc)
  when (raw_cmd.valid && is_cisc_funct && !rob.io.busy) {
    is_cisc_mode       := true.B
    raw_cisc_cmd.valid := true.B
    raw_cmd.ready      := raw_cisc_cmd.ready
  }
  .elsewhen (raw_cmd.valid && !is_cisc_funct && !tiler.io.busy) {
    is_cisc_mode       := false.B
    raw_risc_cmd.valid := true.B
    raw_cmd.ready      := raw_risc_cmd.ready
  }
  */

  counters.io.event_io.collect(load_controller.io.counter)
  counters.io.event_io.collect(store_controller.io.counter)
  counters.io.event_io.collect(ex_controller.io.counter)

  /*
  tiler.io.issue.load.ready := false.B
  tiler.io.issue.store.ready := false.B
  tiler.io.issue.exec.ready := false.B
  */

  reservation_station.io.issue.ld.ready := false.B
  reservation_station.io.issue.st.ready := false.B
  reservation_station.io.issue.ex.ready := false.B

  /*
  when (is_cisc_mode) {
    load_controller.io.cmd  <> tiler.io.issue.load
    store_controller.io.cmd <> tiler.io.issue.store
    ex_controller.io.cmd  <> tiler.io.issue.exec
  }
  .otherwise {
    load_controller.io.cmd.valid := rob.io.issue.ld.valid
    rob.io.issue.ld.ready := load_controller.io.cmd.ready
    load_controller.io.cmd.bits.cmd := rob.io.issue.ld.cmd
    load_controller.io.cmd.bits.cmd.inst.funct := rob.io.issue.ld.cmd.inst.funct
    load_controller.io.cmd.bits.rob_id.push(rob.io.issue.ld.rob_id)

    store_controller.io.cmd.valid := rob.io.issue.st.valid
    rob.io.issue.st.ready := store_controller.io.cmd.ready
    store_controller.io.cmd.bits.cmd := rob.io.issue.st.cmd
    store_controller.io.cmd.bits.cmd.inst.funct := rob.io.issue.st.cmd.inst.funct
    store_controller.io.cmd.bits.rob_id.push(rob.io.issue.st.rob_id)

    ex_controller.io.cmd.valid := rob.io.issue.ex.valid
    rob.io.issue.ex.ready := ex_controller.io.cmd.ready
    ex_controller.io.cmd.bits.cmd := rob.io.issue.ex.cmd
    ex_controller.io.cmd.bits.cmd.inst.funct := rob.io.issue.ex.cmd.inst.funct
    ex_controller.io.cmd.bits.rob_id.push(rob.io.issue.ex.rob_id)
  }
  */

  load_controller.io.cmd.valid := reservation_station.io.issue.ld.valid
  reservation_station.io.issue.ld.ready := load_controller.io.cmd.ready
  load_controller.io.cmd.bits := reservation_station.io.issue.ld.cmd
  load_controller.io.cmd.bits.rob_id.push(reservation_station.io.issue.ld.rob_id)

  store_controller.io.cmd.valid := reservation_station.io.issue.st.valid
  reservation_station.io.issue.st.ready := store_controller.io.cmd.ready
  store_controller.io.cmd.bits := reservation_station.io.issue.st.cmd
  store_controller.io.cmd.bits.rob_id.push(reservation_station.io.issue.st.rob_id)

  ex_controller.io.cmd.valid := reservation_station.io.issue.ex.valid
  reservation_station.io.issue.ex.ready := ex_controller.io.cmd.ready
  ex_controller.io.cmd.bits := reservation_station.io.issue.ex.cmd
  ex_controller.io.cmd.bits.rob_id.push(reservation_station.io.issue.ex.rob_id)

  // Wire up scratchpad to controllers
  spad.module.io.dma.read <> load_controller.io.dma
  spad.module.io.dma.write <> store_controller.io.dma

  // FP4 SPAD_REQUANT next in the vector queue and not yet started (driven at the vector-queue issue below)
  val sr_fp4_hold = WireInit(false.B)
  if (outer.config.use_mx_scaling) {
    spad.module.io.loop_bounds := ex_controller.io.mx.get.loop_bounds

    // acc memory -> requantizer; defaults
    spad.module.io.mx_req_io <> mx_requantizer.get.io.mxacc_req
    // SPAD_REQUANT owns the requantizer while active; BF16 acc beats share it beat by beat, quantized ones wait
    sr.foreach { u =>
      val rq = mx_requantizer.get.io.mxacc_req
      val acc = spad.module.io.mx_req_io
      // FP4 output packs two beats per output (requantizer pair state), so it never shares
      val share = u.io.active && !u.io.fp4 && acc.mx_mode === MxFloatFormat.BF16 && !ex_controller.io.mx.get.lut_en_out
      val last_sr = RegInit(false.B)   // alternate when both have a beat
      val pick_sr = u.io.rq_in.valid && (!acc.mx_data_in.valid || !last_sr)
      val out_sr = mx_requantizer.get.io.sr_tag_out
      when (rq.mx_data_in.fire) { last_sr := pick_sr }
      when (share) {
        rq.mx_data_in.valid := u.io.rq_in.valid || acc.mx_data_in.valid
        when (pick_sr) {
          rq.mx_data_in.bits := DontCare
          rq.mx_data_in.bits.full_mx_data_in := u.io.rq_in.bits.asTypeOf(rq.mx_data_in.bits.full_mx_data_in)
          rq.mx_data_in.bits.fromDMA := true.B
          rq.mx_data_in.bits.chunk_id := 0.U
          rq.mx_data_in.bits.acc_bank_id := 0.U
        }
        rq.mx_mode := Mux(pick_sr, 0.U, MxFloatFormat.BF16)
        rq.mx_fp8_altfmt := false.B
        mx_requantizer.get.io.quant_mode.valid := true.B   // SPAD_REQUANT's beats quantize to E4M3
        mx_requantizer.get.io.quant_mode.bits := 0.U
        acc.mx_data_in.ready := rq.mx_data_in.ready && !pick_sr
        rq.mx_data_out.ready := Mux(out_sr, u.io.rq_out.ready, acc.mx_data_out.ready)
        acc.mx_data_out.valid := rq.mx_data_out.valid && !out_sr
      } .elsewhen (u.io.active) {
        mx_requantizer.get.io.out_fp6 := 0.U   // SPAD_REQUANT picks its own output format
        rq.mx_data_in.valid := u.io.rq_in.valid
        rq.mx_data_in.bits := DontCare
        rq.mx_data_in.bits.full_mx_data_in := u.io.rq_in.bits.asTypeOf(rq.mx_data_in.bits.full_mx_data_in)
        rq.mx_data_in.bits.fromDMA := true.B
        rq.mx_data_in.bits.chunk_id := 0.U
        rq.mx_data_in.bits.acc_bank_id := 0.U
        rq.mx_mode := Mux(u.io.fp4, Mux(u.io.lut, Mux(u.io.lut_fp6, MxFloatFormat.FP6, MxFloatFormat.FP8), MxFloatFormat.FP4), 0.U)
        rq.mx_fp8_altfmt := u.io.lut && u.io.lut_alt
        acc.mx_data_in.ready := false.B
        rq.mx_data_out.ready := u.io.rq_out.ready
        acc.mx_data_out.valid := false.B
      }
      // an FP4 SPAD_REQUANT is next: hold new acc beats so in-flight ones drain first (FP4 never shares)
      when (sr_fp4_hold) {
        rq.mx_data_in.valid := false.B
        acc.mx_data_in.ready := false.B
      }
      mx_requantizer.get.io.sr_tag_in := Mux(share, pick_sr, u.io.active)
      u.io.rq_in.ready := u.io.active && rq.mx_data_in.ready && (!share || pick_sr)
      u.io.rq_out.valid := u.io.active && rq.mx_data_out.valid && (!share || out_sr)
      u.io.rq_out.bits := rq.mx_data_out.bits.quant_mx_data_out.asUInt
      u.io.rq_out_garbage := rq.mx_data_out.bits.is_garbage
      spad.module.io.sr_write.get <> u.io.wr
      mx_requantizer.get.io.linear_scales := u.io.active
      mx_requantizer.get.io.linear_gn := u.io.linear_gn
      mx_requantizer.get.io.linear_m := u.io.linear_m
      mx_requantizer.get.io.linear_base := u.io.linear_base
      mx_requantizer.get.io.linear_resident := u.io.linear_resident
      sr_lut_active := u.io.active && u.io.lut
      sr_lut_g := u.io.lut_g
      u.io.flush_busy := mx_requantizer.get.io.scale_flush_busy || sfout_outstanding =/= 0.U
    }

    // Writing to spad from ex
    for (i <- 0 until outer.config.sp_banks) {
      spad.module.io.srams.write(i).addr := ex_controller.io.srams.write(i).addr  // Default assignments
      spad.module.io.srams.write(i).mask := ex_controller.io.srams.write(i).mask.take(spad.module.io.srams.write(i).mask.length)

      ex_controller.io.srams.write(i).ready := spad.module.io.srams.write(i).ready
      spad.module.io.srams.write(i).valid := ex_controller.io.srams.write(i).valid

      val spad_data_vec = ex_controller.io.srams.write(i).data.asTypeOf(Vec(outer.config.meshColumns*outer.config.tileColumns, UInt(12.W)))
      spad.module.io.srams.write(i).data := VecInit(spad_data_vec.map(a => a(7, 0))).asUInt
    }

  } else {
    ex_controller.io.srams.read <> spad.module.io.srams.read
    ex_controller.io.srams.write <> spad.module.io.srams.write

    spad.module.io.loop_bounds := DontCare
    spad.module.io.mx_req_io.mx_data_out.valid := false.B
    spad.module.io.mx_req_io.mx_data_out.bits := DontCare
    spad.module.io.mx_req_io.mx_data_in.ready := false.B
  }
  spad.module.io.acc.read_req <> ex_controller.io.acc.read_req
  ex_controller.io.acc.read_resp <> spad.module.io.acc.read_resp
  ex_controller.io.acc.write <> spad.module.io.acc.write

  // Im2Col unit (not built when has_im2col = false: the ExecuteController reads the scratchpad directly)
  if (!outer.config.has_im2col) {
    Seq(CounterEvent.IM2COL_MEM_CYCLES, CounterEvent.IM2COL_ACTIVE_CYCLES, CounterEvent.IM2COL_TRANSPOSER_WAIT_CYCLE)
      .foreach(e => counters.io.event_io.connectEventSignal(e, false.B))
    ex_controller.io.im2col.req.ready := false.B
    ex_controller.io.im2col.resp.valid := false.B
    ex_controller.io.im2col.resp.bits := 0.U.asTypeOf(ex_controller.io.im2col.resp.bits)
    (ex_controller.io.srams.read zip spad_read).foreach { case (ex_read, spad_read) =>
      spad_read.req <> ex_read.req
      ex_read.resp.valid := spad_read.resp.valid
      ex_read.resp.bits := spad_read.resp.bits
      spad_read.resp.ready := ex_read.resp.ready
    }
  } else {
  val im2col = withClock (gated_clock) { Module(new Im2Col(outer.config)) }

  // Wire up Im2col
  counters.io.event_io.collect(im2col.io.counter)
  // im2col.io.sram_reads <> spad.module.io.srams.read
  im2col.io.req <> ex_controller.io.im2col.req
  ex_controller.io.im2col.resp <> im2col.io.resp

  // Wire arbiter for ExecuteController and Im2Col scratchpad reads
  (ex_controller.io.srams.read, im2col.io.sram_reads, spad_read).zipped.foreach { case (ex_read, im2col_read, spad_read) =>
    val req_arb = Module(new Arbiter(new ScratchpadReadReq(n=sp_bank_entries), 2))

    req_arb.io.in(0) <> ex_read.req
    req_arb.io.in(1) <> im2col_read.req

    spad_read.req <> req_arb.io.out

    // TODO if necessary, change how the responses are handled when fromIm2Col is added to spad read interface

    ex_read.resp.valid := spad_read.resp.valid
    im2col_read.resp.valid := spad_read.resp.valid

    ex_read.resp.bits := spad_read.resp.bits
    im2col_read.resp.bits := spad_read.resp.bits

    spad_read.resp.ready := ex_read.resp.ready || im2col_read.resp.ready
  }
  }

  // Wire up controllers to ROB
  reservation_station.io.alloc.valid := false.B
  // rob.io.alloc.bits := compressed_cmd.bits
  reservation_station.io.alloc.bits := unrolled_cmd.bits

  /*
  //=========================================================================
  // committed insn return path to frontends
  //=========================================================================

  //-------------------------------------------------------------------------
  // cisc
  tiler.io.completed.exec.valid := ex_controller.io.completed.valid
  tiler.io.completed.exec.bits := ex_controller.io.completed.bits

  tiler.io.completed.load <> load_controller.io.completed
  tiler.io.completed.store <> store_controller.io.completed

  // mux with cisc frontend arbiter
  tiler.io.completed.exec.valid  := ex_controller.io.completed.valid && is_cisc_mode
  tiler.io.completed.load.valid  := load_controller.io.completed.valid && is_cisc_mode
  tiler.io.completed.store.valid := store_controller.io.completed.valid && is_cisc_mode
  */

  //-------------------------------------------------------------------------
  // risc
  val reservation_station_completed_arb = Module(new Arbiter(UInt(log2Up(reservation_station_entries).W), 4))
  val vec_completed = reservation_station_completed_arb.io.in(3)   // driven by the vector-queue tracker below

  reservation_station_completed_arb.io.in(0).valid := ex_controller.io.completed.valid
  reservation_station_completed_arb.io.in(0).bits := ex_controller.io.completed.bits

  reservation_station_completed_arb.io.in(1) <> load_controller.io.completed
  reservation_station_completed_arb.io.in(2) <> store_controller.io.completed

  // mux with cisc frontend arbiter
  reservation_station_completed_arb.io.in(0).valid := ex_controller.io.completed.valid // && !is_cisc_mode
  reservation_station_completed_arb.io.in(1).valid := load_controller.io.completed.valid // && !is_cisc_mode
  reservation_station_completed_arb.io.in(2).valid := store_controller.io.completed.valid // && !is_cisc_mode

  reservation_station.io.completed.valid := reservation_station_completed_arb.io.out.valid
  reservation_station.io.completed.bits := reservation_station_completed_arb.io.out.bits
  reservation_station_completed_arb.io.out.ready := true.B

  // 4th RS queue: VPU_EXEC / SPAD_REQUANT, retired once the unit is idle
  val vec_issue = reservation_station.io.issue.vec
  val vec_is_sr = vec_issue.cmd.cmd.inst.funct === SPAD_REQUANT
  val vpu_n = outer.config.vpu_params.units
  val vpu_cmd_ready = VecInit(Seq.tabulate(vpu_n)(i => spad.module.io.vpu_cmd.map(_(i).ready).getOrElse(false.B)))
  // SPAD_REQUANT waits until the requantizer is empty (no acc beat entered for latency + 4 cycles, none at the output)
  sr_fp4_hold := reservation_station.io.vec_sr_fp4_waiting && !sr.map(_.io.active).getOrElse(false.B)
  val rq_quiet_fp4 = WireInit(true.B)
  val rq_quiet = mx_requantizer.map { r =>
    val lat = outer.config.requantizer.get.pipelineLatency + 4
    val quiet = RegInit(0.U(log2Ceil(lat + 1).W))
    // lat + 4 cycles with no beat entering or waiting at the output means the pipeline is empty
    val quiet_all = RegInit(0.U(log2Ceil(lat + 1).W))
    when (r.io.mxacc_req.mx_data_in.fire || r.io.mxacc_req.mx_data_out.valid) { quiet_all := 0.U }
      .elsewhen (quiet_all =/= lat.U) { quiet_all := quiet_all + 1.U }
    // BF16 beats share with SPAD_REQUANT: only quantized beats must drain
    val q_in = r.io.mxacc_req.mx_data_in.fire && r.io.mxacc_req.mx_mode =/= MxFloatFormat.BF16
    val acc_bf16 = spad.module.io.mx_req_io.mx_mode === MxFloatFormat.BF16 && !ex_controller.io.mx.get.lut_en_out
    when (q_in) { quiet := 0.U } .elsewhen (quiet =/= lat.U) { quiet := quiet + 1.U }
    rq_quiet_fp4 := quiet_all === lat.U
    quiet === lat.U && (!r.io.mxacc_req.mx_data_out.valid || acc_bf16)
  }.getOrElse(true.B)
  val sr_flush_free = !mx_requantizer.map(_.io.scale_flush_busy).getOrElse(false.B) && sfout_outstanding === 0.U
  val sr_free = sr_flush_free && rq_quiet
  val sr_free_fp4 = sr_flush_free && rq_quiet_fp4
  val sr_ready = sr.map(_.io.cmd.ready && sr_free).getOrElse(false.B)
  val sr_ready_fp4 = sr.map(_.io.cmd.ready && sr_free_fp4).getOrElse(false.B)
  val vec_sr_fp4 = vec_issue.cmd.cmd.rs2(32) || vec_issue.cmd.cmd.rs2(33)   // 4-bit output (FP4 or LUT)
  // one command in flight per vector unit; a VPU command goes to the first free VPU
  val vpu_run = RegInit(VecInit(Seq.fill(vpu_n)(false.B)))
  val sr_run = RegInit(false.B)
  val vpu_free = VecInit(Seq.tabulate(vpu_n)(i => vpu_cmd_ready(i) && !vpu_run(i)))
  val vpu_pick = PriorityEncoderOH(vpu_free)
  reservation_station.io.vec_unit_ready := VecInit(vpu_free.asUInt.orR, sr_ready && !sr_run, sr_ready_fp4 && !sr_run)
  reservation_station.io.vec_pending_banks := spad.module.io.vpu_pending_banks
  reservation_station.io.mx_packed_acc := use_mx_scaling.B   // per entry: its own weight packing
  spad.module.io.vpu_cmd.foreach(_.zipWithIndex.foreach { case (c, i) =>
    c.valid := vec_issue.valid && !vec_is_sr && vpu_pick(i)
    c.bits := gemmini.vpu.VpuCmd.decode(vec_issue.cmd.cmd.rs1, vec_issue.cmd.cmd.rs2, c.bits.addrW)
  })
  sr.foreach { u =>
    u.io.cmd.valid := vec_issue.valid && vec_is_sr && Mux(vec_sr_fp4, sr_free_fp4, sr_free)
    u.io.cmd.bits := SpadRequantCmd.decode(vec_issue.cmd.cmd.rs1, vec_issue.cmd.cmd.rs2, u.io.cmd.bits.addrW)
  }
  vec_issue.ready := Mux(vec_is_sr, Mux(vec_sr_fp4, sr_ready_fp4, sr_ready) && !sr_run, vpu_free.asUInt.orR)
  val vpu_rob = Reg(Vec(vpu_n, UInt(ROB_ID_WIDTH.W)))
  val sr_rob = Reg(UInt(ROB_ID_WIDTH.W))
  for (i <- 0 until vpu_n) when (vec_issue.fire && !vec_is_sr && vpu_pick(i)) { vpu_run(i) := true.B; vpu_rob(i) := vec_issue.rob_id }
  when (vec_issue.fire && vec_is_sr) { sr_run := true.B; sr_rob := vec_issue.rob_id }
  // one completion port: the VPUs first, then SPAD_REQUANT; a finished unit waits its turn
  val unit_done = VecInit(Seq.tabulate(vpu_n)(i => vpu_run(i) && !spad.module.io.vpu_unit_busy(i)) :+
    (sr_run && !sr.map(_.io.busy).getOrElse(false.B)))
  val done_sel = PriorityEncoderOH(unit_done)
  vec_completed.valid := unit_done.asUInt.orR
  vec_completed.bits := Mux1H(done_sel, vpu_rob :+ sr_rob)
  for (i <- 0 until vpu_n) when (vec_completed.fire && done_sel(i)) { vpu_run(i) := false.B }
  when (vec_completed.fire && done_sel(vpu_n)) { sr_run := false.B }
  val vec_run = vpu_run.asUInt.orR || sr_run
  assert(!(vec_issue.fire && vec_is_sr && sr_run), "SPAD_REQUANT issued while one is still running")

  // Wire up global RoCC signals
  val scale_flush_busy = mx_requantizer.map(_.io.scale_flush_busy).getOrElse(false.B)
  io.busy := raw_cmd_head.valid || loop_conv_unroller_busy || loop_matmul_unroller_busy || reservation_station.io.busy || spad.module.io.busy || unrolled_cmd.valid || loop_cmd.valid || conv_cmd.valid || scale_loader_busy || lut_loader_busy ||
    spad.module.io.vpu_busy || sr.map(_.io.busy).getOrElse(false.B) || vec_run || sfout_outstanding =/= 0.U || scale_flush_busy
  // (without LoopConv, conv_cmd is the held command itself)
  loops_unrolling := loop_conv_unroller_busy || loop_matmul_unroller_busy || (if (has_loop_conv) conv_cmd.valid else false.B)

  // A config at the head of the execute queue is applied once the stores it waits for are complete in the reservation
  // station and their data is out of the store path. Younger stores wait for the config, so all data there is older.
  reservation_station.io.cfg_id := 0.U
  val store_beats = spad.module.io.store_busy   // store data that has not passed the requantizer yet, or has just done so
  val cfg_flush = WireDefault(false.B)
  if (use_mx_scaling) ex_controller.io.mx.get.cfg_stores_done := true.B
  if (use_mx_scaling && outer.config.mx_ordered_store_configs) {
    val mx = ex_controller.io.mx.get
    val store_data = store_beats || sfout_outstanding =/= 0.U || scale_flush_busy
    val flat_data = RegInit(false.B)   // the store path may hold data of a flat store
    flat_data := reservation_station.io.flat_st_issued || (flat_data && store_data)
    reservation_station.io.cfg_id := mx.cfg_id
    mx.cfg_stores_done := reservation_station.io.cfg_stores_done &&
      !(mx.cfg_waits(1) && store_data) && !(mx.cfg_waits(0) && flat_data)
    cfg_flush := mx.cfg_waits =/= 0.U && reservation_station.io.cfg_stores_done && !store_beats
  }
  // The requantizer collects the block scales of a column into words. A word that the stores so far leave partly filled
  // is written out as soon as something waits for it: a config behind those stores, a SPAD_REQUANT, or a fence (no store
  // is left anywhere in the accelerator).
  mx_requantizer.foreach(_.io.scale_flush := cfg_flush ||
    (reservation_station.io.vec_sr_waiting && rq_quiet && !store_beats) ||
    !(raw_cmd_head.valid || loops_unrolling || loop_cmd.valid || unrolled_cmd.valid || reservation_station.io.st_busy ||
      store_beats))

  io.interrupt := tlb.io.exp.map(_.interrupt).reduce(_ || _)

  // assert(!io.interrupt, "Interrupt handlers have not been written yet")

  // Cycle counters
  val incr_ld_cycles = load_controller.io.busy && !store_controller.io.busy && !ex_controller.io.busy
  val incr_st_cycles = !load_controller.io.busy && store_controller.io.busy && !ex_controller.io.busy
  val incr_ex_cycles = !load_controller.io.busy && !store_controller.io.busy && ex_controller.io.busy

  val incr_ld_st_cycles = load_controller.io.busy && store_controller.io.busy && !ex_controller.io.busy
  val incr_ld_ex_cycles = load_controller.io.busy && !store_controller.io.busy && ex_controller.io.busy
  val incr_st_ex_cycles = !load_controller.io.busy && store_controller.io.busy && ex_controller.io.busy

  val incr_ld_st_ex_cycles = load_controller.io.busy && store_controller.io.busy && ex_controller.io.busy

  counters.io.event_io.connectEventSignal(CounterEvent.MAIN_LD_CYCLES, incr_ld_cycles)
  counters.io.event_io.connectEventSignal(CounterEvent.MAIN_ST_CYCLES, incr_st_cycles)
  counters.io.event_io.connectEventSignal(CounterEvent.MAIN_EX_CYCLES, incr_ex_cycles)
  counters.io.event_io.connectEventSignal(CounterEvent.MAIN_LD_ST_CYCLES, incr_ld_st_cycles)
  counters.io.event_io.connectEventSignal(CounterEvent.MAIN_LD_EX_CYCLES, incr_ld_ex_cycles)
  counters.io.event_io.connectEventSignal(CounterEvent.MAIN_ST_EX_CYCLES, incr_st_ex_cycles)
  counters.io.event_io.connectEventSignal(CounterEvent.MAIN_LD_ST_EX_CYCLES, incr_ld_st_ex_cycles)

  // Issue commands to controllers
  // TODO we combinationally couple cmd.ready and cmd.valid signals here
  // when (compressed_cmd.valid) {
  when (unrolled_cmd.valid) {
    // val config_cmd_type = cmd.bits.rs1(1,0) // TODO magic numbers

    //val funct = unrolled_cmd.bits.inst.funct
    val risc_funct = unrolled_cmd.bits.cmd.inst.funct

    val is_flush = risc_funct === FLUSH_CMD
    val is_counter_op = risc_funct === COUNTER_OP
    val is_clock_gate_en = risc_funct === CLKGATE_EN
    val is_mx_load_scales = risc_funct === MX_LOAD_SCALES
    val is_mx_load_lut = risc_funct === MX_LOAD_LUT
    val is_mx_lut_disable = outer.config.use_mx_scaling.B && risc_funct === MX_LUT_DISABLE
    val is_mx_scale_fmt = outer.config.use_mx_scaling.B && risc_funct === MX_SCALE_FMT

    /*
    val is_load = (funct === LOAD_CMD) || (funct === CONFIG_CMD && config_cmd_type === CONFIG_LOAD)
    val is_store = (funct === STORE_CMD) || (funct === CONFIG_CMD && config_cmd_type === CONFIG_STORE)
    val is_ex = (funct === COMPUTE_AND_FLIP_CMD || funct === COMPUTE_AND_STAY_CMD || funct === PRELOAD_CMD) ||
    (funct === CONFIG_CMD && config_cmd_type === CONFIG_EX)
    */

    when (is_flush) {
      val skip = unrolled_cmd.bits.cmd.rs1(0)
      tlb.io.exp.foreach(_.flush_skip := skip)
      tlb.io.exp.foreach(_.flush_retry := !skip)

      unrolled_cmd.ready := true.B // TODO should we wait for an acknowledgement from the TLB?
    }

    .elsewhen (is_counter_op) {
      // If this is a counter access/configuration command, execute immediately
      counters.io.in.valid := unrolled_cmd.valid
      unrolled_cmd.ready := counters.io.in.ready
      counters.io.in.bits := unrolled_cmd.bits.cmd
    }

    .elsewhen (is_clock_gate_en) {
      unrolled_cmd.ready := true.B
    }

    .elsewhen (is_mx_scale_fmt) {
      // takes effect at once, not in program order with queued work: gemmini_fence() before it
      unrolled_cmd.ready := true.B
      mx_scale_fmt.foreach { r => when (unrolled_cmd.valid) {
        val rs1 = unrolled_cmd.bits.cmd.rs1
        val rs2 = unrolled_cmd.bits.cmd.rs2
        r.a_fmt := rs1(2, 0); r.w_fmt := rs1(5, 3); r.out_fmt := rs1(8, 6)
        r.a_base := rs2(7, 0).asSInt; r.w_base := rs2(15, 8).asSInt; r.out_base := rs2(23, 16).asSInt
      } }
    }

    .elsewhen (is_mx_lut_disable) {
      unrolled_cmd.ready := true.B
      when (unrolled_cmd.valid) {
        mx_lut_en := false.B
        mx_lut_a_en := false.B
        mx_lut_b_en := false.B
      }
    }

    .otherwise {
      if (outer.config.use_mx_scaling) {
        // MX_LOAD_SCALES goes to the DMA loader (not the RS); io.busy holds until it finishes, so fences order it
        when (is_mx_load_scales) {
          scale_loader_start.get.valid     := unrolled_cmd.valid
          // rs1[39:0] addr, rs1[63:40] DRAM row pitch; rs2[31:0] bytes/row, [32] sel, [45:33] dest, [53:46] rows,
          // [54] gated (loop-managed)
          scale_loader_start.get.bits.addr  := unrolled_cmd.bits.cmd.rs1(39, 0)
          scale_loader_start.get.bits.pitch := unrolled_cmd.bits.cmd.rs1(63, 40)
          scale_loader_start.get.bits.len   := unrolled_cmd.bits.cmd.rs2(31, 0)
          scale_loader_start.get.bits.sel   := unrolled_cmd.bits.cmd.rs2(32).asBool
          scale_loader_start.get.bits.dest  := unrolled_cmd.bits.cmd.rs2(45, 33)
          scale_loader_start.get.bits.rows  := unrolled_cmd.bits.cmd.rs2(53, 46)
          scale_loader_start.get.bits.gated := unrolled_cmd.bits.cmd.rs2(54).asBool
          scale_loader_start.get.bits.lay_v := true.B
          scale_loader_start.get.bits.lay_q := MxCmdMode.quad(Mux(unrolled_cmd.bits.cmd.rs2(32), unrolled_cmd.bits.mxMode.wgt,
            unrolled_cmd.bits.mxMode.act))
          unrolled_cmd.ready := scale_loader_start.get.ready
        } .elsewhen (is_mx_load_lut) {
          if (!has_quant_lut) {
            // No QuantLut: retire MX_LOAD_LUT as a no-op; lut_en stays off so E4M3 runs single-throughput.
            unrolled_cmd.ready := true.B
          } else {
            lut_loader_start.get.valid     := unrolled_cmd.valid
            lut_loader_start.get.bits.addr := unrolled_cmd.bits.cmd.rs1(coreMaxAddrBits - 1, 0)
            lut_loader_start.get.bits.num  := unrolled_cmd.bits.cmd.rs2(31, 0)
            lut_loader_start.get.bits.sel  := unrolled_cmd.bits.cmd.rs2(33, 32)
            lut_loader_start.get.bits.entry_bits := unrolled_cmd.bits.cmd.rs2(39, 34)
            // [40] half mode, [41] half, [42] gated (loop-managed act-in codebooks, issued by LoopMatmul's LdL)
            lut_loader_start.get.bits.half_mode := unrolled_cmd.bits.cmd.rs2(40).asBool
            lut_loader_start.get.bits.half      := unrolled_cmd.bits.cmd.rs2(41)
            lut_loader_start.get.bits.gated     := unrolled_cmd.bits.cmd.rs2(42).asBool
            unrolled_cmd.ready := lut_loader_start.get.ready
            when (unrolled_cmd.valid && unrolled_cmd.ready && !unrolled_cmd.bits.cmd.rs2(42)) {
              mx_lut_en := true.B
              val lsel = unrolled_cmd.bits.cmd.rs2(33, 32)   // 1=act, 0=weight, 2=output
              when (lsel === 1.U) { mx_lut_a_en := true.B }
              .elsewhen (lsel === 0.U) { mx_lut_b_en := true.B }
            }
          }
        } .otherwise {
          reservation_station.io.alloc.valid := true.B
          when(reservation_station.io.alloc.fire) { unrolled_cmd.ready := true.B }
        }
      } else {
        reservation_station.io.alloc.valid := true.B
        when(reservation_station.io.alloc.fire) {
          unrolled_cmd.ready := true.B
        }
      }
    }
  }

  // Debugging signals
  val pipeline_stall_counter = RegInit(0.U(32.W))
  when (io.cmd.fire) {
    pipeline_stall_counter := 0.U
  }.elsewhen(io.busy) {
    pipeline_stall_counter := pipeline_stall_counter + 1.U
  }
  assert(pipeline_stall_counter < 10000000.U, "pipeline stall")

  /*
  //=========================================================================
  // Wire up global RoCC signals
  //=========================================================================
  io.busy := raw_cmd.valid || unrolled_cmd.valid || rob.io.busy || spad.module.io.busy || tiler.io.busy
  io.interrupt := tlb.io.exp.interrupt

  // hack
  when(is_cisc_mode || !(unrolled_cmd.valid || rob.io.busy || tiler.io.busy)){
    tlb.io.exp.flush_retry := cmd_fsm.io.flush_retry
    tlb.io.exp.flush_skip  := cmd_fsm.io.flush_skip
  }
  */

  //=========================================================================
  // Performance Counters Access
  //=========================================================================

}
