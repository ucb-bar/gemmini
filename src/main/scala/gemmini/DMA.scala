
package gemmini

import chisel3._
import chisel3.util._

import org.chipsalliance.cde.config.Parameters
import freechips.rocketchip.diplomacy.{IdRange, LazyModule, LazyModuleImp}
import freechips.rocketchip.tile.{CoreBundle, HasCoreParameters}
import freechips.rocketchip.tilelink._
import freechips.rocketchip.rocket.MStatus
import freechips.rocketchip.rocket.constants.MemoryOpConstants

import Util._

import midas.targetutils.PerfCounter
import midas.targetutils.SynthesizePrintf

class StreamReadRequest[U <: Data](spad_rows: Int, acc_rows: Int, mvin_scale_t_bits: Int)(implicit p: Parameters) extends CoreBundle {
  val vaddr = UInt(coreMaxAddrBits.W)
  val spaddr = UInt(log2Up(spad_rows max acc_rows).W) // TODO use LocalAddr in DMA
  val is_acc = Bool()
  val accumulate = Bool()
  val has_acc_bitwidth = Bool()
  val scale = UInt(mvin_scale_t_bits.W)
  val status = new MStatus
  val len = UInt(16.W) // TODO magic number
  val repeats = UInt(16.W) // TODO magic number
  val pixel_repeats = UInt(8.W) // TODO magic number
  val block_stride = UInt(16.W) // TODO magic number
  val cmd_id = UInt(8.W) // TODO magic number

}

class StreamReadResponse[U <: Data](spadWidth: Int, accWidth: Int, spad_rows: Int, acc_rows: Int, aligned_to: Int, mvin_scale_t_bits: Int)
                        (implicit p: Parameters) extends CoreBundle {
  val data = UInt((spadWidth max accWidth).W)
  val addr = UInt(log2Up(spad_rows max acc_rows).W)
  val mask = Vec((spadWidth max accWidth) / (aligned_to * 8) max 1, Bool())
  val is_acc = Bool()
  val accumulate = Bool()
  val has_acc_bitwidth = Bool()
  val scale = UInt(mvin_scale_t_bits.W)
  val repeats = UInt(16.W) // TODO magic number
  val pixel_repeats = UInt(16.W) // TODO magic number
  val len = UInt(16.W) // TODO magic number
  val last = Bool()
  val bytes_read = UInt(8.W) // TODO magic number
  val cmd_id = UInt(8.W) // TODO magic number

}

class StreamReader[T <: Data, U <: Data, V <: Data](config: GemminiArrayConfig[T, U, V], nXacts: Int, beatBits: Int, maxBytes: Int, spadWidth: Int, accWidth: Int, aligned_to: Int,
                   spad_rows: Int, acc_rows: Int, meshRows: Int, use_tlb_register_filter: Boolean, use_firesim_simulation_counters: Boolean)
                  (implicit p: Parameters) extends LazyModule {
  val core = LazyModule(new StreamReaderCore(config, nXacts, beatBits, maxBytes, spadWidth, accWidth, aligned_to, spad_rows, acc_rows, meshRows, use_tlb_register_filter, use_firesim_simulation_counters))
  val node = core.node

  lazy val module = new Impl
  class Impl extends LazyModuleImp(this) {

    val io = IO(new Bundle {
      val req = Flipped(Decoupled(new StreamReadRequest(spad_rows, acc_rows, config.mvin_scale_t_bits)))
      val resp = Decoupled(new StreamReadResponse(spadWidth, accWidth, spad_rows, acc_rows, aligned_to, config.mvin_scale_t_bits))
      // dma_dual_lane: the second lane's rows (scratchpad only; accumulator mvins stay on lane 0)
      val resp2 = Option.when(config.dma_dual_lane)(Decoupled(new StreamReadResponse(spadWidth, accWidth, spad_rows, acc_rows, aligned_to, config.mvin_scale_t_bits)))
      // dma_line_gather: whole-line writes (4 scratchpad rows, 64 B) from the LineGather
      val line = Option.when(config.dma_line_gather)(Decoupled(new LineGatherWrite(log2Up(spad_rows max acc_rows), 4 * spadWidth,
        log2Up((nXacts / meshRows) + 1))))
      val tlb = new FrontendTLBIO
      val busy = Output(Bool())
      val flush = Input(Bool())

      val counter = new CounterEventIO()
    })

    val nCmds = (nXacts / meshRows) + 1

    val xactTracker = Module(new XactTracker(nXacts, maxBytes, spadWidth, accWidth, spad_rows, acc_rows, maxBytes, config.mvin_scale_t_bits, nCmds, use_firesim_simulation_counters))

    val beatPacker = Module(new BeatMerger(beatBits, maxBytes, spadWidth, accWidth, spad_rows, acc_rows, maxBytes, aligned_to, meshRows, config.mvin_scale_t_bits, nCmds))

    core.module.io.req <> io.req
    io.tlb <> core.module.io.tlb
    io.busy := xactTracker.io.busy // || the LineGather's slots, below
    core.module.io.flush := io.flush

    xactTracker.io.alloc <> core.module.io.reserve

    val beat = core.module.io.beatData
    // the entry that goes with the response the BeatMerger takes (the LineGather's fallback entry with the line gather)
    val bpEntry = Wire(chiselTypeOf(xactTracker.io.peek.entry))
    bpEntry := xactTracker.io.peek.entry
    if (!config.dma_dual_lane && !config.dma_line_gather) {
      xactTracker.io.peek.xactid := RegEnableThru(beat.bits.xactid, beatPacker.io.req.fire)
      xactTracker.io.peek.pop := beatPacker.io.in.fire && beat.bits.last

      beat.ready := beatPacker.io.in.ready
      beatPacker.io.req.valid := beat.valid
      beatPacker.io.req.bits := xactTracker.io.peek.entry
      beatPacker.io.req.bits.lg_len_req := beat.bits.lg_len_req
      beatPacker.io.in.valid := beat.valid
      beatPacker.io.in.bits := beat.bits.data
    }

    def drive(resp: DecoupledIO[StreamReadResponse[_]], bp: BeatMerger[_]): Unit = {
      bp.io.out.ready := resp.ready
      resp.valid := bp.io.out.valid
      resp.bits.data := bp.io.out.bits.data
      resp.bits.addr := bp.io.out.bits.addr
      resp.bits.mask := bp.io.out.bits.mask
      resp.bits.is_acc := bp.io.out.bits.is_acc
      resp.bits.accumulate := bp.io.out.bits.accumulate
      resp.bits.has_acc_bitwidth := bp.io.out.bits.has_acc_bitwidth
      resp.bits.scale := RegEnable(bpEntry.scale, bp.io.req.fire)
      resp.bits.repeats := RegEnable(bpEntry.repeats, bp.io.req.fire)
      resp.bits.pixel_repeats := RegEnable(bpEntry.pixel_repeats, bp.io.req.fire)
      resp.bits.len := RegEnable(bpEntry.len, bp.io.req.fire)
      resp.bits.cmd_id := RegEnable(bpEntry.cmd_id, bp.io.req.fire)
      resp.bits.bytes_read := RegEnable(bpEntry.bytes_to_read, bp.io.req.fire)
      resp.bits.last := bp.io.out.bits.last
    }
    // dma_line_gather: every response goes through the LineGather (entry looked up combinationally from the beat's
    // source, tracker entry freed when the response is taken); what it does not gather comes out of its fallback port
    // into the BeatMerger. Every response is one beat, so the BeatMerger takes its request and data together.
    val lineGather = Option.when(config.dma_line_gather) {
      require(!config.dma_dual_lane, "dma_line_gather replaces dma_dual_lane")
      require(beatBits / 8 >= maxBytes && beatBits == 4 * spadWidth, "dma_line_gather: one 4-row beat per read response")
      val g = Module(new LineGather[Nothing](chiselTypeOf(xactTracker.io.peek.entry), beatBits, spadWidth,
        config.dma_line_gather_slots, config.dma_line_gather_timeout))
      xactTracker.io.peek.xactid := beat.bits.xactid
      xactTracker.io.peek.pop := beat.fire && beat.bits.last
      g.io.in.valid := beat.valid
      g.io.in.bits.entry := xactTracker.io.peek.entry
      g.io.in.bits.entry.lg_len_req := beat.bits.lg_len_req
      g.io.in.bits.data := beat.bits.data
      beat.ready := g.io.in.ready

      bpEntry := g.io.fb.bits.entry
      beatPacker.io.req.valid := g.io.fb.valid
      beatPacker.io.req.bits := g.io.fb.bits.entry
      beatPacker.io.in.valid := g.io.fb.valid
      beatPacker.io.in.bits := g.io.fb.bits.data
      g.io.fb.ready := beatPacker.io.req.ready

      io.line.get <> g.io.out
      io.busy := xactTracker.io.busy || g.io.busy
      g
    }

    drive(io.resp, beatPacker)

    // Dual lane: a second BeatMerger takes a response whenever the first is still draining one, so two responses turn
    // into scratchpad rows at once (each BeatMerger writes one row per cycle). Every response is one beat (a beat is at
    // least a whole request), so a BeatMerger takes its request and its data in the same cycle, and the tracker entry
    // is looked up combinationally from the beat's source.
    val beatPacker2 = Option.when(config.dma_dual_lane) {
      require(beatBits / 8 >= maxBytes, "dma_dual_lane: every read response must be one beat")
      val bp2 = Module(new BeatMerger(beatBits, maxBytes, spadWidth, accWidth, spad_rows, acc_rows, maxBytes, aligned_to, meshRows, config.mvin_scale_t_bits, nCmds))
      xactTracker.io.peek.xactid := beat.bits.xactid
      val entry = xactTracker.io.peek.entry
      // Steer by the response's first scratchpad row parity: even rows on lane 0, odd rows on lane 1. A response for
      // DRAM row k writes rows base + k + j * block_stride; DRAM row k + 1's response writes their pair partners, so
      // with parity steering the two lanes hold the two rows of a pair and the bank's dual write (Scratchpad
      // ScratchpadBank write2, `pair`) merges them into one two-row write: 2 rows / cycle per bank instead of ~1.1
      // when lane 1 only took a response while lane 0 was busy (its rows then rarely paired with lane 0's).
      // Accumulator responses stay on lane 0.
      val odd = entry.addr(0) && !entry.is_acc
      val to0 = beatPacker.io.req.ready && !odd
      val to1 = bp2.io.req.ready && odd
      for ((bp, sel) <- Seq((beatPacker, to0), (bp2, to1))) {
        bp.io.req.valid := beat.valid && sel
        bp.io.req.bits := entry
        bp.io.req.bits.lg_len_req := beat.bits.lg_len_req
        bp.io.in.valid := beat.valid && sel
        bp.io.in.bits := beat.bits.data
      }
      beat.ready := (to0 && beatPacker.io.in.ready) || (to1 && bp2.io.in.ready)
      xactTracker.io.peek.pop := beat.fire && beat.bits.last
      drive(io.resp2.get, bp2)
      bp2
    }

    io.counter := DontCare
    io.counter.collect(core.module.io.counter)
    io.counter.collect(xactTracker.io.counter)
    io.counter.connectEventSignal(CounterEvent.RDMA_XACT_FULL_CYCLES, !xactTracker.io.alloc.ready)
  }
}

class StreamReadBeat (val nXacts: Int, val beatBits: Int, val maxReqBytes: Int) extends Bundle {
  val xactid = UInt(log2Up(nXacts).W)
  val data = UInt(beatBits.W)
  val lg_len_req = UInt(log2Up(log2Up(maxReqBytes+1)+1).W)
  val last = Bool()
}

// TODO StreamReaderCore and StreamWriter are actually very alike. Is there some parent class they could both inherit from?
class StreamReaderCore[T <: Data, U <: Data, V <: Data](config: GemminiArrayConfig[T, U, V], nXacts: Int, beatBits: Int,
                                                        maxBytes: Int, spadWidth: Int, accWidth: Int, aligned_to: Int,
                                                        spad_rows: Int, acc_rows: Int, meshRows: Int,
                                                        use_tlb_register_filter: Boolean,
                                                        use_firesim_simulation_counters: Boolean)
                                 (implicit p: Parameters) extends LazyModule {
  val node = TLClientNode(Seq(TLMasterPortParameters.v1(Seq(TLClientParameters(
    name = "stream-reader", sourceId = IdRange(0, nXacts))))))

  require(isPow2(aligned_to))

  // TODO when we request data from multiple rows which are actually contiguous in main memory, we should merge them into fewer requests

  lazy val module = new Impl
  class Impl extends LazyModuleImp(this) with HasCoreParameters with MemoryOpConstants {
    val (tl, edge) = node.out(0)

    val spadWidthBytes = spadWidth / 8
    val accWidthBytes = accWidth / 8
    val beatBytes = beatBits / 8

    val nCmds = (nXacts / meshRows) + 1

    val io = IO(new Bundle {
      val req = Flipped(Decoupled(new StreamReadRequest(spad_rows, acc_rows, config.mvin_scale_t_bits)))
      val reserve = new XactTrackerAllocIO(nXacts, maxBytes, spadWidth, accWidth, spad_rows, acc_rows, maxBytes, config.mvin_scale_t_bits, nCmds)
      val beatData = Decoupled(new StreamReadBeat(nXacts, beatBits, maxBytes))
      val tlb = new FrontendTLBIO
      val flush = Input(Bool())
      val counter = new CounterEventIO()
    })

    val s_idle :: s_req_new_block :: Nil = Enum(2)
    val state = RegInit(s_idle)

    val req = Reg(new StreamReadRequest(spad_rows, acc_rows, config.mvin_scale_t_bits))
    val vaddr = req.vaddr

    val bytesRequested = Reg(UInt(log2Ceil(spadWidthBytes max accWidthBytes max maxBytes).W)) // TODO this only needs to count up to (dataBytes/aligned_to), right?
    val bytesLeft = Mux(req.has_acc_bitwidth, req.len * (config.accType.getWidth / 8).U, req.len * (config.weightStorageType.getWidth / 8).U) - bytesRequested

    val state_machine_ready_for_req = WireInit(state === s_idle)
    io.req.ready := state_machine_ready_for_req

    // Select the size and mask of the TileLink request
    class Packet extends Bundle {
      val size = UInt(log2Up(maxBytes+1).W)
      val lg_size = UInt(log2Ceil(log2Ceil(maxBytes+1)).W)
      val bytes_read = UInt(log2Up(maxBytes+1).W)
      val shift = UInt(log2Up(maxBytes).W)
      //val paddr = UInt(paddrBits.W)
      val vaddr = UInt(vaddrBits.W)
    }

    // TODO Can we filter out the larger read_sizes here if the systolic array is small, in the same way that we do so
    // for the write_sizes down below?
    val read_sizes = ((aligned_to max beatBytes) to maxBytes by aligned_to).
      filter(s => isPow2(s)).
      filter(s => s % beatBytes == 0)
    val read_packets = read_sizes.map { s =>
      val lg_s = log2Ceil(s)
      val vaddr_aligned_to_size = if (s == 1) vaddr else Cat(vaddr(vaddrBits-1, lg_s), 0.U(lg_s.W))
      val vaddr_offset = if (s > 1) vaddr(lg_s-1, 0) else 0.U

      val packet = Wire(new Packet())
      packet.size := s.U
      packet.lg_size := lg_s.U
      packet.bytes_read := minOf(s.U - vaddr_offset, bytesLeft)
      packet.shift := vaddr_offset
      packet.vaddr := vaddr_aligned_to_size

      packet
    }
    val read_packet = read_packets.reduce { (acc, p) =>
      Mux(p.bytes_read > acc.bytes_read, p, acc)
    }
    val read_vaddr = read_packet.vaddr
    val read_lg_size = read_packet.lg_size
    val read_bytes_read = read_packet.bytes_read
    val read_shift = read_packet.shift

    // Firing off TileLink read requests and allocating space inside the reservation buffer for them
    val get = edge.Get(
      fromSource = io.reserve.xactid,
      toAddress = 0.U, //read_paddr,
      lgSize = read_lg_size
    )._2

    class TLBundleAWithInfo extends Bundle {
      val tl_a = tl.a.bits.cloneType
      val vaddr = Output(UInt(vaddrBits.W))
      val status = Output(new MStatus)
    }

    val untranslated_a = Wire(Decoupled(new TLBundleAWithInfo))
    untranslated_a.valid := state === s_req_new_block && io.reserve.ready
    untranslated_a.bits.tl_a := get
    untranslated_a.bits.vaddr := read_vaddr
    untranslated_a.bits.status := req.status

    // 0 goes to retries, 1 goes to state machine
    val retry_a = Wire(Decoupled(new TLBundleAWithInfo))
    val tlb_arb = Module(new Arbiter(new TLBundleAWithInfo, 2))
    tlb_arb.io.in(0) <> retry_a
    tlb_arb.io.in(1) <> untranslated_a

    val tlb_q = Module(new Queue(new TLBundleAWithInfo, 1, pipe=true))
    tlb_q.io.enq <> tlb_arb.io.out

    io.tlb.req.valid := tlb_q.io.deq.valid
    io.tlb.req.bits := DontCare
    io.tlb.req.bits.tlb_req.vaddr := tlb_q.io.deq.bits.vaddr
    io.tlb.req.bits.tlb_req.passthrough := false.B
    io.tlb.req.bits.tlb_req.size := 0.U // send_size
    io.tlb.req.bits.tlb_req.cmd := M_XRD
    io.tlb.req.bits.status := tlb_q.io.deq.bits.status

    val translate_q = Module(new Queue(new TLBundleAWithInfo, 1, pipe=true))
    translate_q.io.enq <> tlb_q.io.deq
    translate_q.io.deq.ready := true.B

    retry_a.valid := translate_q.io.deq.valid && (io.tlb.resp.miss || !tl.a.ready)
    retry_a.bits := translate_q.io.deq.bits
    assert(retry_a.ready)

    tl.a.valid := translate_q.io.deq.valid && !io.tlb.resp.miss
    tl.a.bits := translate_q.io.deq.bits.tl_a
    tl.a.bits.address := io.tlb.resp.paddr

    io.reserve.valid := state === s_req_new_block && untranslated_a.ready // TODO decouple "reserve.valid" from "tl.a.ready"
    io.reserve.entry.shift := read_shift
    io.reserve.entry.is_acc := req.is_acc
    io.reserve.entry.accumulate := req.accumulate
    io.reserve.entry.has_acc_bitwidth := req.has_acc_bitwidth
    io.reserve.entry.scale := req.scale
    io.reserve.entry.repeats := req.repeats
    io.reserve.entry.pixel_repeats := req.pixel_repeats
    io.reserve.entry.len := req.len
    io.reserve.entry.block_stride := req.block_stride
    io.reserve.entry.lg_len_req := DontCare // TODO just remove this from the IO completely
    io.reserve.entry.bytes_to_read := read_bytes_read
    io.reserve.entry.cmd_id := req.cmd_id

    io.reserve.entry.addr := req.spaddr + req.block_stride *
      Mux(req.has_acc_bitwidth,
        // We only add "if" statements here to satisfy the Verilator linter. The code would be cleaner without the
        // "if" condition and the "else" clause. Similarly, the width expansions are also there to satisfy the Verilator
        // linter, despite making the code uglier.
        if (bytesRequested.getWidth >= log2Up(accWidthBytes+1)) bytesRequested / accWidthBytes.U(bytesRequested.getWidth.W) else 0.U,
        if (bytesRequested.getWidth >= log2Up(spadWidthBytes+1)) bytesRequested / spadWidthBytes.U(bytesRequested.getWidth.W) else 0.U)
    io.reserve.entry.spad_row_offset := Mux(req.has_acc_bitwidth, bytesRequested % accWidthBytes.U, bytesRequested % spadWidthBytes.U)

    when (untranslated_a.fire) {
      val next_vaddr = req.vaddr + read_bytes_read // send_size
      val new_page = next_vaddr(pgIdxBits-1, 0) === 0.U
      req.vaddr := next_vaddr

      bytesRequested := bytesRequested + read_bytes_read // send_size

      // when (send_size >= bytesLeft) {
      when (read_bytes_read >= bytesLeft) {
        // We're done with this request at this point
        state_machine_ready_for_req := true.B
        state := s_idle
      }
    }

    // Forward TileLink read responses to the reservation buffer
    val d_beat = Wire(Decoupled(new StreamReadBeat(nXacts, beatBits, maxBytes)))
    tl.d.ready := d_beat.ready
    d_beat.valid := tl.d.valid
    d_beat.bits.xactid := tl.d.bits.source
    d_beat.bits.data := tl.d.bits.data
    d_beat.bits.lg_len_req := tl.d.bits.size
    d_beat.bits.last := edge.last(tl.d)
    if (config.dma_resp_buffer) {
      // dma_resp_buffer: room for every beat of every outstanding read (at most nXacts requests in flight, source ids
      // 0 until nXacts), so tl.d.ready only drops if the buffer is full, which cannot happen
      val beatsPerXact = (maxBytes * 8 / beatBits) max 1
      io.beatData <> Queue(d_beat, nXacts * beatsPerXact, useSyncReadMem = true)
    } else {
      io.beatData <> d_beat
    }
    // TODO the size data is already returned from TileLink, so there's no need for us to store it in the XactTracker ourselves

    // Accepting requests to kick-start the state machine
    when (io.req.fire) {
      req := io.req.bits
      bytesRequested := 0.U

      state := s_req_new_block
    }

    // Performance counter
    io.counter := DontCare
    CounterEventIO.init(io.counter)
    io.counter.connectEventSignal(CounterEvent.RDMA_ACTIVE_CYCLE, state =/= s_idle)
    io.counter.connectEventSignal(CounterEvent.RDMA_TLB_WAIT_CYCLES, io.tlb.resp.miss)
    io.counter.connectEventSignal(CounterEvent.RDMA_TL_WAIT_CYCLES, tl.a.valid && !tl.a.ready)

    // External counters
    val total_bytes_read = RegInit(0.U(CounterExternal.EXTERNAL_WIDTH.W))
    when (io.counter.external_reset) {
      total_bytes_read := 0.U
    }.elsewhen (tl.d.fire) {
      total_bytes_read := total_bytes_read + (1.U << tl.d.bits.size)
    }

    io.counter.connectExternalCounter(CounterExternal.RDMA_BYTES_REC, total_bytes_read)

    if (use_firesim_simulation_counters) {
      PerfCounter(state =/= s_idle, "rdma_active_cycles", "cycles during which the read dma is active")
      PerfCounter(tl.a.ready && translate_q.io.deq.valid && io.tlb.resp.miss, "rdma_tlb_wait_cycles", "cycles during which the read dma is stalling as it waits for a TLB response")
      PerfCounter(tl.a.valid && !tl.a.ready, "rdma_tl_wait_cycles", "cycles during which the read dma is stalling as it waits for the TileLink port to be available")

      val cntr = Counter(500000)
      when (cntr.inc()) {
        printf(SynthesizePrintf("RDMA bytes rec: %d\n", total_bytes_read))
      }
    }
  }
}

class StreamWriteRequest(val dataWidth: Int, val maxBytes: Int)(implicit p: Parameters) extends CoreBundle {
  val vaddr = UInt(coreMaxAddrBits.W)
  val physical = Bool()
  val data = UInt(dataWidth.W)
  val len = UInt(log2Up((dataWidth/8 max maxBytes)+1).W) // The number of bytes to write
  val block = UInt(8.W) // TODO magic number
  val status = new MStatus

  // Pooling variables
  val pool_en = Bool()
  val store_en = Bool()
}

class StreamWriter[T <: Data: Arithmetic](nXacts: Int, beatBits: Int, maxBytes: Int, dataWidth: Int, aligned_to: Int,
                                          inputType: T, block_cols: Int, use_tlb_register_filter: Boolean,
                                          use_firesim_simulation_counters: Boolean)
                  (implicit p: Parameters) extends LazyModule {
  val node = TLClientNode(Seq(TLMasterPortParameters.v1(Seq(TLClientParameters(
    name = "stream-writer", sourceId = IdRange(0, nXacts))))))
//  val spad_node = TLClientNode(Seq(TLMasterPortParameters.v1(Seq(TLClientParameters(
//    name = "spad-writer", sourceId = IdRange(0, nXacts))))))

  require(isPow2(aligned_to))

  lazy val module = new Impl
  class Impl extends LazyModuleImp(this) with HasCoreParameters with MemoryOpConstants {
    val (tl, edge) = node.out(0)
//    val (tl_spad, edge_spad) = spad_node.out(0)
    val dataBytes = dataWidth / 8
    val beatBytes = beatBits / 8
    val lgBeatBytes = log2Ceil(beatBytes)
    val maxBeatsPerReq = maxBytes / beatBytes
    val inputTypeRowBytes = block_cols * inputType.getWidth / 8
    val maxBlocks = maxBytes / inputTypeRowBytes

    require(beatBytes > 0)

    val io = IO(new Bundle {
      val req = Flipped(Decoupled(new StreamWriteRequest(dataWidth, maxBytes)))
      val tlb = new FrontendTLBIO
      val busy = Output(Bool())
      val flush = Input(Bool())
      val counter = new CounterEventIO()
    })

    val (s_idle :: s_writing_new_block :: s_writing_beats :: Nil) = Enum(3)
    val state = RegInit(s_idle)

    val req = Reg(new StreamWriteRequest(dataWidth, maxBytes))

    // TODO use the same register to hold data_blocks and data_single_block, so that this Mux here is not necessary
    val data_blocks = Reg(Vec(maxBlocks, UInt((inputTypeRowBytes * 8).W)))
    val data_single_block = Reg(UInt(dataWidth.W)) // For data that's just one-block-wide
    val data = Mux(req.block === 0.U, data_single_block, data_blocks.asUInt)

    val bytesSent = Reg(UInt((log2Ceil((dataBytes max maxBytes)+1) + 1).W))  // TODO this only needs to count up to (dataBytes/aligned_to), right?
    val bytesLeft = req.len - bytesSent

    val xactBusy = RegInit(0.U(nXacts.W))
    val xactOnehot = PriorityEncoderOH(~xactBusy)
    val xactId = OHToUInt(xactOnehot)

    val xactBusy_fire = WireInit(false.B)
    val xactBusy_add = Mux(xactBusy_fire, (1.U << xactId).asUInt, 0.U)
    val xactBusy_remove = ~Mux(tl.d.fire, (1.U << tl.d.bits.source).asUInt, 0.U)
    xactBusy := (xactBusy | xactBusy_add) & xactBusy_remove.asUInt

    val state_machine_ready_for_req = WireInit(state === s_idle)
    io.req.ready := state_machine_ready_for_req
    io.busy := xactBusy.orR || (state =/= s_idle)

    val vaddr = req.vaddr

    // Select the size and mask of the TileLink request
    class Packet extends Bundle {
      val size = UInt(log2Ceil(maxBytes+1).W)
      val lg_size = UInt(log2Ceil(log2Ceil(maxBytes+1)+1).W)
      val mask = Vec(maxBeatsPerReq, Vec(beatBytes, Bool()))
      val vaddr = UInt(vaddrBits.W)
      val is_full = Bool()

      val bytes_written = UInt(log2Up(maxBytes+1).W)
      val bytes_written_per_beat = Vec(maxBeatsPerReq, UInt(log2Up(beatBytes+1).W))

      def total_beats(dummy: Int = 0) = Mux(size < beatBytes.U, 1.U, size / beatBytes.U(size.getWidth.W)) // The width expansion is added here solely to satsify Verilator's linter
    }

    val smallest_write_size = aligned_to max beatBytes
    val write_sizes = (smallest_write_size to maxBytes by aligned_to).
      filter(s => isPow2(s)).
      filter(s => s % beatBytes == 0) /*.
      filter(s => s <= dataBytes*2 || s == smallest_write_size)*/
    val write_packets = write_sizes.map { s =>
      val lg_s = log2Ceil(s)
      val vaddr_aligned_to_size = if (s == 1) vaddr else Cat(vaddr(vaddrBits-1, lg_s), 0.U(lg_s.W))
      val vaddr_offset = if (s > 1) vaddr(lg_s - 1, 0) else 0.U

      val mask = (0 until maxBytes).map { i => i.U >= vaddr_offset && i.U < vaddr_offset +& bytesLeft && (i < s).B }

      val bytes_written = {
        Mux(vaddr_offset +& bytesLeft > s.U, s.U - vaddr_offset, bytesLeft)
      }

      val packet = Wire(new Packet())
      packet.size := s.U
      packet.lg_size := lg_s.U
      packet.mask := VecInit(mask.grouped(beatBytes).map(v => VecInit(v)).toSeq)
      packet.vaddr := vaddr_aligned_to_size
      packet.is_full := mask.take(s).reduce(_ && _)

      packet.bytes_written := bytes_written
      packet.bytes_written_per_beat.zipWithIndex.foreach { case (b, i) =>
        val start_of_beat = i * beatBytes
        val end_of_beat = (i+1) * beatBytes

        val left_shift = Mux(vaddr_offset >= start_of_beat.U && vaddr_offset < end_of_beat.U,
          vaddr_offset - start_of_beat.U,
          0.U)

        val right_shift = Mux(vaddr_offset +& bytesLeft >= start_of_beat.U && vaddr_offset +& bytesLeft < end_of_beat.U,
          end_of_beat.U - (vaddr_offset +& bytesLeft),
          0.U)

        val too_early = vaddr_offset >= end_of_beat.U
        val too_late = vaddr_offset +& bytesLeft <= start_of_beat.U

        b := Mux(too_early || too_late, 0.U, beatBytes.U - (left_shift +& right_shift))
      }

      packet
    }
    val best_write_packet = write_packets.reduce { (acc, p) =>
      Mux(p.bytes_written > acc.bytes_written, p, acc)
    }
    val write_packet = RegEnableThru(best_write_packet, state === s_writing_new_block)

    val write_size = write_packet.size
    val lg_write_size = write_packet.lg_size
    val write_beats = write_packet.total_beats()
    val write_vaddr = write_packet.vaddr
    val write_full = write_packet.is_full

    val beatsLeft = Reg(UInt(log2Up(maxBytes/aligned_to).W))
    val beatsSent = Mux(state === s_writing_new_block, 0.U, write_beats - beatsLeft)

    val write_mask = write_packet.mask(beatsSent)
    val write_shift = PriorityEncoder(write_mask)

    val bytes_written_this_beat = write_packet.bytes_written_per_beat(beatsSent)

    // Firing off TileLink write requests
    val putFull = edge.Put(
      fromSource = RegEnableThru(xactId, state === s_writing_new_block),
      toAddress = 0.U,
      lgSize = lg_write_size,
      data = (data >> (bytesSent * 8.U)).asUInt
    )._2

    val putPartial = edge.Put(
      fromSource = RegEnableThru(xactId, state === s_writing_new_block),
      toAddress = 0.U,
      lgSize = lg_write_size,
      data = ((data >> (bytesSent * 8.U)) << (write_shift * 8.U)).asUInt,
      mask = write_mask.asUInt
    )._2

    class TLBundleAWithInfo extends Bundle {
      val tl_a = tl.a.bits.cloneType
      val vaddr = Output(UInt(vaddrBits.W))
      val status = Output(new MStatus)
      val passthrough = Output(Bool())
    }

    val untranslated_a = Wire(Decoupled(new TLBundleAWithInfo))
    xactBusy_fire := untranslated_a.fire && state === s_writing_new_block
    untranslated_a.valid := (state === s_writing_new_block || state === s_writing_beats) && !xactBusy.andR
    untranslated_a.bits.tl_a := Mux(write_full, putFull, putPartial)
    untranslated_a.bits.vaddr := write_vaddr
    untranslated_a.bits.status := req.status
    untranslated_a.bits.passthrough := req.physical

    // 0 goes to retries, 1 goes to state machine
    val retry_a = Wire(Decoupled(new TLBundleAWithInfo))
    val shadow_retry_a = Module(new Queue(new TLBundleAWithInfo, 1))
    shadow_retry_a.io.enq.valid := false.B
    shadow_retry_a.io.enq.bits := DontCare
    val tlb_arb = Module(new Arbiter(new TLBundleAWithInfo, 3))
    tlb_arb.io.in(0) <> retry_a
    tlb_arb.io.in(1) <> shadow_retry_a.io.deq
    tlb_arb.io.in(2) <> untranslated_a

    val tlb_q = Module(new Queue(new TLBundleAWithInfo, 1, pipe=true))
    tlb_q.io.enq <> tlb_arb.io.out

    io.tlb.req.valid := tlb_q.io.deq.fire
    io.tlb.req.bits := DontCare
    io.tlb.req.bits.tlb_req.vaddr := tlb_q.io.deq.bits.vaddr
    io.tlb.req.bits.tlb_req.passthrough := tlb_q.io.deq.bits.passthrough
    io.tlb.req.bits.tlb_req.size := 0.U // send_size
    io.tlb.req.bits.tlb_req.cmd := M_XWR
    io.tlb.req.bits.status := tlb_q.io.deq.bits.status

    val translate_q = Module(new Queue(new TLBundleAWithInfo, 1, pipe=true))
    translate_q.io.enq <> tlb_q.io.deq
    when (retry_a.valid) {
      translate_q.io.enq.valid := false.B
      shadow_retry_a.io.enq.valid := tlb_q.io.deq.valid
      shadow_retry_a.io.enq.bits  := tlb_q.io.deq.bits
    }
    translate_q.io.deq.ready := tl.a.ready || io.tlb.resp.miss

    retry_a.valid := translate_q.io.deq.valid && io.tlb.resp.miss
    retry_a.bits := translate_q.io.deq.bits
    assert(!(retry_a.valid && !retry_a.ready))

    tl.a.valid := translate_q.io.deq.valid && !io.tlb.resp.miss
    tl.a.bits := translate_q.io.deq.bits.tl_a
    tl.a.bits.address := RegEnableThru(io.tlb.resp.paddr, RegNext(io.tlb.req.fire))

    tl.d.ready := xactBusy.orR

    when (untranslated_a.fire) {
      when (state === s_writing_new_block) {
        beatsLeft := write_beats - 1.U

        val next_vaddr = req.vaddr + write_packet.bytes_written
        req.vaddr := next_vaddr

        bytesSent := bytesSent + bytes_written_this_beat

        when (write_beats === 1.U) {
          when (bytes_written_this_beat >= bytesLeft) {
            // We're done with this request at this point
            state_machine_ready_for_req := true.B
            state := s_idle
          }
        }.otherwise {
          state := s_writing_beats
        }
      }.elsewhen(state === s_writing_beats) {
        beatsLeft := beatsLeft - 1.U
        bytesSent := bytesSent + bytes_written_this_beat

        assert(beatsLeft > 0.U)

        when (beatsLeft === 1.U) {
          when (bytes_written_this_beat >= bytesLeft) {
            // We're done with this request at this point
            state_machine_ready_for_req := true.B
            state := s_idle
          }.otherwise {
            state := s_writing_new_block
          }
        }
      }
    }

    // Accepting requests to kick-start the state machine
    when (io.req.fire) {
      val pooled = {
        val cols = dataWidth / inputType.getWidth
        val v1 = io.req.bits.data.asTypeOf(Vec(cols, inputType))
        val v2 = data_single_block.asTypeOf(Vec(cols, inputType))
        val m = v1.zip(v2)
        VecInit(m.zipWithIndex.map{case ((x, y), i) => if (i < block_cols) maxOf(x, y) else y}).asUInt
      }

      req := io.req.bits
      req.len := io.req.bits.block * inputTypeRowBytes.U + io.req.bits.len

      data_single_block := Mux(io.req.bits.pool_en, pooled, io.req.bits.data)
      data_blocks(io.req.bits.block) := io.req.bits.data

      bytesSent := 0.U

      state := Mux(io.req.bits.store_en, s_writing_new_block, s_idle)

      assert(io.req.bits.len <= (block_cols * inputType.getWidth / 8).U || io.req.bits.block === 0.U, "DMA can't write multiple blocks to main memory when writing full accumulator output")
      assert(!io.req.bits.pool_en || io.req.bits.block === 0.U, "Can't pool with block-mvout")
    }

    // Performance counter
    CounterEventIO.init(io.counter)
    io.counter.connectEventSignal(CounterEvent.WDMA_ACTIVE_CYCLE, state =/= s_idle)
    io.counter.connectEventSignal(CounterEvent.WDMA_TLB_WAIT_CYCLES, io.tlb.resp.miss)
    io.counter.connectEventSignal(CounterEvent.WDMA_TL_WAIT_CYCLES, tl.a.valid && !tl.a.ready)

    // External counters
    val total_bytes_sent = RegInit(0.U(CounterExternal.EXTERNAL_WIDTH.W))
    when (tl.d.fire) {
      total_bytes_sent := total_bytes_sent + (1.U << tl.d.bits.size)
    }

    val total_latency = RegInit(0.U(CounterExternal.EXTERNAL_WIDTH.W))
    total_latency := total_latency + PopCount(xactBusy)

    when (io.counter.external_reset) {
      total_bytes_sent := 0.U
      total_latency := 0.U
    }

    io.counter.connectExternalCounter(CounterExternal.WDMA_BYTES_SENT, total_bytes_sent)
    io.counter.connectExternalCounter(CounterExternal.WDMA_TOTAL_LATENCY, total_latency)

    // Write requests in flight, as the read DMA's (XactTracker)
    val inflight = PopCount(xactBusy)
    val inflight_max = RegInit(0.U(log2Up(nXacts + 1).W))
    inflight_max := Mux(inflight > inflight_max, inflight, inflight_max)
    PerfCounter(inflight, "wdma_inflight_sum", "write DMA requests in flight, summed over cycles")
    PerfCounter(inflight =/= 0.U, "wdma_inflight_busy_cycles", "cycles with any write DMA request in flight")
    PerfCounter(inflight >= (nXacts / 2).U, "wdma_inflight_half_cycles", "cycles with at least half the write DMA limit in flight")
    PerfCounter(xactBusy.andR, "wdma_inflight_full_cycles", "cycles with the write DMA limit in flight (no new request can issue)")
    PerfCounter.identity(inflight_max, "wdma_inflight_max", "most write DMA requests in flight at once so far")

    if (use_firesim_simulation_counters) {
      PerfCounter(state =/= s_idle, "wdma_active_cycles", "cycles during which write read dma is active")
      PerfCounter(tl.a.ready && translate_q.io.deq.valid && io.tlb.resp.miss, "wdma_tlb_wait_cycles", "cycles during which the write dma is stalling as it waits for a TLB response")
      PerfCounter(tl.a.valid && !tl.a.ready, "wdma_tl_wait_cycles", "cycles during which the write dma is stalling as it waits for the TileLink port to be available")

      val cntr = Counter(500000)
      when(cntr.inc()) {
        printf(SynthesizePrintf("WDMA bytes sent: %d\n", total_bytes_sent))
        printf(SynthesizePrintf("WDMA total latency: %d\n", total_latency))
      }
    }
  }
}
