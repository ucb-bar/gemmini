package gemmini

import chisel3._
import org.chipsalliance.cde.config.{Config, Parameters}
import freechips.rocketchip.diplomacy.{LazyModule, ValName}
import freechips.rocketchip.subsystem._
import freechips.rocketchip.tile.{BuildRoCC, OpcodeSet}

object GemminiMxFPConfigs {
  import Arithmetic.MxFloatArithmetic._
  import mxgen.{MxConfig, MxFormat}
  import mxgen.MxPEParams.{mode0, mode2, mode4, mode6, mode8, mode11, mode13}

  type MxCfg = GemminiArrayConfig[MxFloat, Float, Float]
  type Lane = (Int, Int, Int)

  def prodPrecision(dim: Int): Seq[MxFloat] = Seq.fill(dim)(MxFloat(4, 4, 4, true, false))
  def accPrecision(dim: Int): Seq[MxFloat] = {
    def bf16 = MxFloat(8, 8, 4, true, false)
    if (dim <= 8) Seq.fill(dim)(bf16)
    else Seq.fill(8)(MxFloat(4, 5, 4, true, false)) ++ Seq.fill(2)(MxFloat(4, 6, 4, true, false)) ++
      Seq.fill(5)(MxFloat(4, 7, 4, true, false)) ++ Seq.fill(dim - 15)(bf16)
  }

  val fp4: Lane = (2, 2, 2)
  val e3m2: Lane = (3, 3, 2)
  val e4m3: Lane = (4, 4, 2)
  val e4m3s: Lane = (4, 4, 1)

  // wCodebooks: weight codebooks, 2 loop halves (32 per half -> 64 output columns per LUT loop at G = 1)
  def lut8(proj: LutProjFormat, act: Int = 0, wei: Int = 0, wCodebooks: Int = 64): Option[GemminiLUTConfig] =
    Some(GemminiLUTConfig(Seq(128, 128, 128), Seq(wCodebooks, 64, 64), rdataWidth = 8, raddrWidth = 4, projFormat = proj,
      actCodeWidth = act, weiCodeWidth = wei))

  def lanes(c: MxCfg, act: Lane, wei: Lane, cfg: Option[MxConfig]): MxCfg = {
    def a = MxFloat(act._1, act._2, act._3, false, false, cfg)
    def w = MxFloat(wei._1, wei._2, wei._3, false, false, cfg)
    c.copy(inputType = a, weightType = w, spatialArrayInputType = a, spatialArrayWeightType = w)
  }
  def sym(c: MxCfg, lane: Lane, cfg: MxConfig): MxCfg = lanes(c, lane, lane, Some(cfg))

  def mesh(c: MxCfg, dim: Int): MxCfg = c.copy(
    meshRows = dim, meshColumns = dim,
    meshProdPrecisionList = prodPrecision(dim), meshAccPrecisionList = accPrecision(dim),
    scale_mem = c.scale_mem.map(_.copy(subbankLineSizeInBytes = dim)),
    acc_banks = 1)
  def vpu(c: MxCfg): MxCfg = c.copy(
    has_vpu = true,
    vpu_params = gemmini.vpu.VpuParams(units = 2, lanes = c.meshColumns / 2, expSub = true, expSum = true),
    reservation_station_entries_ld = 32)
  // full BF16 PE arithmetic
  def bf16Arith(c: MxCfg): MxCfg = c.copy(
    meshProdPrecisionList = Seq.fill(c.meshRows)(MxFloat(8, 8, 4, true, false)),
    meshAccPrecisionList = Seq.fill(c.meshRows)(MxFloat(8, 8, 4, true, false)))

  def all(c: MxCfg): MxCfg = lanes(c, e4m3, e4m3, None).copy(lut = lut8(LutFP8E4M3))
  def allAsym(c: MxCfg): MxCfg = sym(c, e4m3, MxConfig.allAsym).copy(lut = lut8(LutFP8E4M3, 8, 8))

  val defaultMxFPConfig = GemminiArrayConfig[MxFloat, Float, Float](
    opcodes = OpcodeSet.custom3,
    headerFileName = "",
    tileRows = 1,
    tileColumns = 1,
    meshRows = 16,
    meshColumns = 16,
    ld_queue_length = 8,
    st_queue_length = 2,
    ex_queue_length = 8,
    reservation_station_entries_ld = 8,
    reservation_station_entries_st = 4,
    reservation_station_entries_ex = 16,
    sp_banks = 4,
    sp_singleported = true,
    acc_banks = 1,
    acc_latency = 2,
    acc_singleported = false,
    acc_sub_banks = 1,
    sp_capacity = CapacityInKilobytes(256),
    shifter_banks = 1,
    dataflow = Dataflow.WS,
    acc_capacity = CapacityInKilobytes(64),
    spad_read_delay = 1,
    dma_maxbytes = 64,
    dma_buswidth = 512,
    max_spad_writer_bytes = 64,
    spad_writer_dma_width = 512,
    aligned_to = 1,
    tlb_size = 4,
    use_tlb_register_filter = true,
    max_in_flight_mem_reqs = 16,
    use_dedicated_tl_port = false,
    use_shared_ext_mem = false,
    use_mx_scaling = true,
    inputType = MxFloat(3, 3, 2, pad=false),
    weightType = MxFloat(3, 3, 2, pad=false),
    accType = MxFloat(8, 8, 4),
    weightStorageType = MxFloat(2, 2, 2, pad=false),
    inputStorageType = MxFloat(2, 2, 2, pad=false),
    accStorageType = MxFloat(8, 8, 4, pad=false),
    spatialArrayInputType = MxFloat(3, 3, 2, pad=false),
    spatialArrayWeightType = MxFloat(3, 3, 2, pad=false),
    spatialArrayOutputType = MxFloat(8, 8, 4, true, false),
    meshProdPrecisionList = prodPrecision(16),
    meshAccPrecisionList = accPrecision(16),
    scaleSize = 32,
    mvin_scale_args = None,
    mvin_scale_acc_args = None,
    mvin_scale_shared = false,
    acc_read_full_width = true,
    acc_read_small_width = true,
    tile_latency = 1,
    ex_read_from_spad = true,
    ex_read_from_acc = true,
    ex_write_to_spad = true,
    acc_store_to_spad = true,
    ex_write_to_acc = true,
    hardcode_d_to_garbage_addr = false,
    has_normalizations = false,
    mesh_output_delay = 0,
    has_training_convs = false,
    has_max_pool = false,
    has_nonlinear_activations = false,
    num_counter = 8,
    requantizer = Some(GemminiRequantizerConfig()),
    scale_mem = Some(GemminiScalingFactorMemConfig(
      baseAddr = 0x10000000L + 0x8000,
      sizeInBytes = 16 << 10,
      subbankLineSizeInBytes = 16,
      subbanksPerBank = 2,
      numBanks = 8,
    ))
  )

  // 16x16, FP4 + E3M2 + E4M3 single (MxConfig.mxGemmini), internal spad output, QuantLut
  val standaloneMxFPConfig = defaultMxFPConfig.copy(
    ex_read_from_acc = false,
    ex_write_to_spad = true,
    sp_singleported = false,
    spad_read_delay = 4,
    tile_latency = 0,
    mesh_output_delay = 1,
    acc_latency = 3,
    num_counter = 8,
    max_in_flight_mem_reqs = 32,
    acc_banks = 2,
    lut = Some(GemminiLUTConfig()),
    scale_mem = Some(defaultMxFPConfig.scale_mem.get.copy(baseAddr = 0x20000000L))
  )
  val dim32MxFPConfig = mesh(standaloneMxFPConfig, 32)
  val dim8MxFPConfig = mesh(standaloneMxFPConfig, 8)

  // Radiance presets
  val e4m3SingleNoLutMxFPConfig = sym(standaloneMxFPConfig, e4m3s, MxConfig.e4m3SingleOnly).copy(lut = None)
  val fp4OnlyMxFPConfig = sym(standaloneMxFPConfig, fp4, MxConfig.fp4Only)

  // Default set: FP4 + E3M2 + E4M3 with VPU, and one change each
  val mxDefault = vpu(standaloneMxFPConfig)
  val mxNoVpu = standaloneMxFPConfig
  val mxNoFp6 = sym(mxDefault, e3m2, MxConfig.mxGemmini.copy(actFormats = Set(MxFormat.FP4, MxFormat.FP8_E4M3),
    weiFormats = Set(MxFormat.FP4, MxFormat.FP8_E4M3), modesOverride = Some(List(mode0, mode8))))
  val mxNoFp8 = sym(mxDefault, e3m2, MxConfig.mxGemmini.copy(actFormats = Set(MxFormat.FP4, MxFormat.FP6_E3M2),
    weiFormats = Set(MxFormat.FP4, MxFormat.FP6_E3M2), modesOverride = Some(List(mode0, mode4))))

  // Single format
  val mxFp4Only = vpu(fp4OnlyMxFPConfig)
  val mxE3M2Only = vpu(sym(standaloneMxFPConfig, e3m2, MxConfig.e3m2Only))
  val mxE4M3Only = vpu(sym(standaloneMxFPConfig, e4m3, MxConfig.e4m3Only)).copy(lut = lut8(LutFP8E4M3))

  // All formats: sym only (modes 0/4/8/9) or every sym + asym pair (all 12 modes)
  val mxAll = vpu(all(standaloneMxFPConfig))
  val mxAllAsym = vpu(allAsym(standaloneMxFPConfig))
  val mxDim32All = vpu(all(dim32MxFPConfig))
  val mxDim8AllAsym = vpu(allAsym(dim8MxFPConfig))

  // BOOM evaluation builds: BF16 PE arithmetic, 2 VPUs, 128 reads in flight, E4M3 runtime LUT (64 weight codebooks/half)
  private val fp4E4M3: Set[MxFormat] = Set(MxFormat.FP4, MxFormat.FP8_E4M3)
  private val fp4E4M3E3M2: Set[MxFormat] = fp4E4M3 + MxFormat.FP6_E3M2
  private val lutE4M3W = lut8(LutFP8E4M3, wCodebooks = 128)
  // E4M3 single act x E4M3 quad wei (mode13, LUT) / single x single (mode8) / E4M3 single x FP4 (mode6)
  val e4m3sE4M3Mx = MxConfig(Set(MxFormat.FP8_E4M3), Set(MxFormat.FP8_E4M3, MxFormat.FP4),
    productFormat = MxFormat.Custom(4, 4), modesOverride = Some(List(mode6, mode8, mode13)),
    inActBusWidth = 8, inWeiBusWidth = 16, expAdderWidths = Seq(4, 4, 4, 4))
  // FP4 + E4M3 (single/quad) both sides + E3M2 (LUT or direct); 16b lanes hold two deprojected 8b codes
  val e4m3Fp4E3M2Mx = MxConfig(fp4E4M3E3M2, fp4E4M3E3M2, productFormat = MxFormat.Custom(4, 4),
    modesOverride = Some(List(mode0, mode2, mode4, mode6, mode8, mode11, mode13)),
    inActBusWidth = 16, inWeiBusWidth = 16, expAdderWidths = Seq(4, 4, 4, 4))
  // no QuantLut: FP4 + E4M3 single; E3M2 widened to E4M3-single
  val e4m3sFp4NoLutMx = MxConfig(fp4E4M3E3M2, fp4E4M3E3M2, productFormat = MxFormat.Custom(4, 4),
    modesOverride = Some(List(mode0, mode2, mode6, mode8)),
    inActBusWidth = 8, inWeiBusWidth = 8, expAdderWidths = Seq(4, 4, 4, 4))
  // default without LUT: FP4 + E4M3 single + E3M2 at the E4M3 rate
  val mxNoLut = vpu(sym(standaloneMxFPConfig, e4m3s, e4m3sFp4NoLutMx)).copy(lut = None)
  private def lutBf16(c: MxCfg, act: Lane, wei: Lane, cfg: MxConfig, lut: Option[GemminiLUTConfig]): MxCfg =
    bf16Arith(vpu(lanes(c, act, wei, Some(cfg)))).copy(lut = lut, acc_banks = 2, max_in_flight_mem_reqs = 128)
  val e4m3LutBf16Dim32IF128MxFPConfig =
    lutBf16(dim32MxFPConfig, e4m3s, e4m3, e4m3sE4M3Mx, lutE4M3W)
  val e4m3Fp4E3M2LutBf16Dim32IF128MxFPConfig =
    lutBf16(dim32MxFPConfig, e4m3, e4m3, e4m3Fp4E3M2Mx, lutE4M3W)
  val e4m3Fp4E3M2NoLutBf16Dim32IF128MxFPConfig =
    lutBf16(dim32MxFPConfig, e4m3s, e4m3s, e4m3sFp4NoLutMx, None)

  // Synthesis / power / FireSim: the FP4 + E4M3 + E3M2 LUT build at 16x16 and 32x32, and 16x16 with runtime eXmY scales
  private def pwrBase(dim: Int): MxCfg = lutBf16(if (dim == 32) dim32MxFPConfig else standaloneMxFPConfig,
    e4m3, e4m3, e4m3Fp4E3M2Mx, lutE4M3W)
  val pwrBaseDim16MxFPConfig = pwrBase(16)
  val pwrBaseDim32MxFPConfig = pwrBase(32)
  val pwrFlexDim16MxFPConfig = pwrBase(16).copy(mx_flex_scales = true)

  // Dual-Gemmini tile (16x16 on custom3 + 8x8 on custom2): FP4 sym (mode0), E4M3 single x FP4 (mode6), E4M3 single sym (mode8)
  val a8w4Mx = MxConfig(fp4E4M3, fp4E4M3, productFormat = MxFormat.Custom(4, 4),
    modesOverride = Some(List(mode0, mode6, mode8)),
    inActBusWidth = 8, inWeiBusWidth = 8, expAdderWidths = Seq(4, 4, 4, 4))
  private def dual(c: MxCfg, op: OpcodeSet): MxCfg =
    vpu(sym(c, e4m3s, a8w4Mx).copy(lut = None, opcodes = op, acc_banks = 2,
      cmd_queue_entries = 256, reservation_station_entries_st = 64))  // deep cmd FIFO: one Gemmini never blocks the other
  val a8w4Dim16MxFPConfig = dual(standaloneMxFPConfig, OpcodeSet.custom3)
  val a8w4Dim8MxFPConfig = dual(dim8MxFPConfig, OpcodeSet.custom2)

  // Hardware parameters from a libgemmini-format YAML (mxconfigs/*.yaml)
  case class YamlParams(path: String, dim: Int = 16, bf16: Boolean = false,
                        formats: Set[String] = Set.empty, dual: Set[String] = Set.empty, features: Set[String] = Set.empty,
                        precision: Map[Int, ((Int, Int), (Int, Int))] = Map.empty, perf: Map[String, Double] = Map.empty) {
    def fail(m: String): Nothing = throw new IllegalArgumentException(s"gemmini: $path: $m")
    def busBits: Int = perf.get("mem.bus_bytes").map(_.toInt * 8).getOrElse(512)
  }

  def readYaml(path: String): YamlParams = {
    val src = scala.io.Source.fromFile(path)
    val lines = try src.getLines().toList finally src.close()
    def list(v: String) = v.stripPrefix("[").stripSuffix("]").split(",").map(_.trim).filter(_.nonEmpty).toSet
    def exmy(v: String) = { val m = "e(\\d+)m(\\d+)".r.findFirstMatchIn(v).get; (m.group(1).toInt, m.group(2).toInt) }
    var y = YamlParams(path)
    var sec = ""
    for (raw <- lines; s = raw.takeWhile(_ != '#').trim if s.nonEmpty) {
      val (k, v) = s.span(_ != ':') match { case (a, b) => (a.trim, b.drop(1).trim) }
      if (!raw.head.isWhitespace) {
        sec = k
        k match {
          case "dim" => y = y.copy(dim = v.toInt)
          case "type" => y = y.copy(bf16 = v == "bf16")
          case "formats" => y = y.copy(formats = list(v))
          case "dual_throughput" => y = y.copy(dual = list(v))
          case "features" => y = y.copy(features = list(v))
          case "mesh_precision" | "perf" =>
          case _ => y.fail(s"key '$k' has no Chisel mapping (dim type formats dual_throughput features mesh_precision perf)")
        }
      } else if (sec == "mesh_precision") {
        val f = s.stripPrefix("-").trim.stripPrefix("{").stripSuffix("}").split(",")
          .map(_.split(":").map(_.trim)).map(a => a(0) -> a(1)).toMap
        val r = f("rows").split("-").map(_.toInt)
        y = y.copy(precision = y.precision ++ (r.head to r.last).map(_ -> (exmy(f("prod")), exmy(f("acc")))))
      } else if (sec == "perf") y = y.copy(perf = y.perf + (k -> v.toDouble))
    }
    y
  }

  private val allFormats = Set("fp4", "e3m2", "e2m3", "e4m3", "e5m2")
  // MX array from the YAML; format sets map onto the presets above, other combinations stop with an error
  def fromYaml(y: YamlParams): MxCfg = {
    if (y.bf16) y.fail("type: bf16 builds GemminiFPConfigs.bf16Dim, not an MX config")
    if (y.formats != allFormats || y.dual != allFormats - "fp4" || !y.features("lut"))
      y.fail("only formats: all five, dual_throughput: all but fp4, with lut, have a Chisel preset")
    val base = if (y.dim == standaloneMxFPConfig.meshRows) standaloneMxFPConfig else mesh(standaloneMxFPConfig, y.dim)
    val fmt = if (y.features("asym")) allAsym(base) else all(base)
    var c = if (y.features("vpu")) vpu(fmt) else fmt
    if (y.precision.nonEmpty) {
      if ((0 until y.dim).exists(r => !y.precision.contains(r))) y.fail(s"mesh_precision must cover rows 0-${y.dim - 1}")
      def mf(em: (Int, Int)) = MxFloat(em._1, em._2 + 1, 4, true, false)
      c = c.copy(meshProdPrecisionList = (0 until y.dim).map(r => mf(y.precision(r)._1)),
        meshAccPrecisionList = (0 until y.dim).map(r => mf(y.precision(r)._2)))
    }
    y.perf.get("acc.banks").foreach(b => c = c.copy(acc_banks = b.toInt))
    y.perf.get("dma.max_in_flight").foreach(n => c = c.copy(max_in_flight_mem_reqs = n.toInt))
    c
  }
}

// Gemmini from a libgemmini-format YAML: type: bf16 builds the BF16 baseline, type: mx the MX array
class WithYamlGemmini(path: String) extends Config((site, here, up) => {
  case BuildRoCC => Seq((p: Parameters) => {
    implicit val q = p; implicit val v = implicitly[ValName]
    val y = GemminiMxFPConfigs.readYaml(path)
    if (y.bf16) {
      import Arithmetic.FloatArithmetic._
      LazyModule(new Gemmini(GemminiFPConfigs.bf16Dim(y.dim)))
    } else LazyModule(new Gemmini(GemminiMxFPConfigs.fromYaml(y)))
  })
})

class WithMxFPGemmini(cfg: GemminiMxFPConfigs.MxCfg) extends Config((site, here, up) => {
  case BuildRoCC => Seq((p: Parameters) => {
    implicit val q = p; implicit val v = implicitly[ValName]
    LazyModule(new Gemmini(cfg))
  })
})

// Two independent MX Gemminis on one tile; they share only the tile's RoCC ports
class WithDualMxFPGemmini(c0: GemminiMxFPConfigs.MxCfg, c1: GemminiMxFPConfigs.MxCfg) extends Config((site, here, up) => {
  case BuildRoCC => Seq(c0, c1).map { cfg => (p: Parameters) => {
    implicit val q = p; implicit val v = implicitly[ValName]
    LazyModule(new Gemmini(cfg))
  }: freechips.rocketchip.tile.LazyRoCC }
})
