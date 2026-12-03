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
  val e4m3SingleNoLutMxFPConfig = sym(standaloneMxFPConfig, e4m3s, MxConfig.e4m3SingleOnly)
    .copy(lut = None, max_in_flight_mem_reqs = 64)  // Radiance's Gemmini
  val fp4OnlyMxFPConfig = sym(standaloneMxFPConfig, fp4, MxConfig.fp4Only)

  // Default set: FP4 + E3M2 + E4M3 with VPU, and one change each
  val mxDefault = vpu(standaloneMxFPConfig)
  val mxNoVpu = standaloneMxFPConfig.copy(headerFileName = "gemmini_params_novpu.h")
  val mxNoFp6 = sym(mxDefault, e3m2, MxConfig.mxGemmini.copy(actFormats = Set(MxFormat.FP4, MxFormat.FP8_E4M3),
    weiFormats = Set(MxFormat.FP4, MxFormat.FP8_E4M3), modesOverride = Some(List(mode0, mode8))))
    .copy(headerFileName = "gemmini_params_nofp6.h")
  val mxNoFp8 = sym(mxDefault, e3m2, MxConfig.mxGemmini.copy(actFormats = Set(MxFormat.FP4, MxFormat.FP6_E3M2),
    weiFormats = Set(MxFormat.FP4, MxFormat.FP6_E3M2), modesOverride = Some(List(mode0, mode4))))
    .copy(headerFileName = "gemmini_params_nofp8.h")

  // Single format
  val mxFp4Only = vpu(fp4OnlyMxFPConfig).copy(headerFileName = "gemmini_params_fp4_vpu.h")
  val mxE3M2Only = vpu(sym(standaloneMxFPConfig, e3m2, MxConfig.e3m2Only)).copy(headerFileName = "gemmini_params_e3m2_vpu.h")
  val mxE4M3Only = vpu(sym(standaloneMxFPConfig, e4m3, MxConfig.e4m3Only)).copy(lut = lut8(LutFP8E4M3),
    headerFileName = "gemmini_params_e4m3_vpu.h")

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
  val mxNoLut = vpu(sym(standaloneMxFPConfig, e4m3s, e4m3sFp4NoLutMx)).copy(lut = None,
    headerFileName = "gemmini_params_nolut.h")
  private def lutBf16(c: MxCfg, act: Lane, wei: Lane, cfg: MxConfig, lut: Option[GemminiLUTConfig], hdr: String): MxCfg =
    bf16Arith(vpu(lanes(c, act, wei, Some(cfg)))).copy(lut = lut, acc_banks = 2, max_in_flight_mem_reqs = 128,
      headerFileName = hdr)
  val e4m3LutBf16Dim32IF128MxFPConfig =
    lutBf16(dim32MxFPConfig, e4m3s, e4m3, e4m3sE4M3Mx, lutE4M3W, "gemmini_params_e4m3_lut_bf16_dim32.h")
  val e4m3Fp4E3M2LutBf16Dim32IF128MxFPConfig =
    lutBf16(dim32MxFPConfig, e4m3, e4m3, e4m3Fp4E3M2Mx, lutE4M3W, "gemmini_params_e4m3_fp4_e3m2_lut_bf16_dim32.h")
  val e4m3Fp4E3M2NoLutBf16Dim32IF128MxFPConfig =
    lutBf16(dim32MxFPConfig, e4m3s, e4m3s, e4m3sFp4NoLutMx, None, "gemmini_params_e4m3_fp4_e3m2_nolut_bf16_dim32.h")

  // Synthesis / power / FireSim: the FP4 + E4M3 + E3M2 LUT build at 16x16 and 32x32, and 16x16 with runtime eXmY scales
  private def pwrBase(dim: Int): MxCfg = lutBf16(if (dim == 32) dim32MxFPConfig else standaloneMxFPConfig,
    e4m3, e4m3, e4m3Fp4E3M2Mx, lutE4M3W, s"gemmini_params_pwr_base_dim$dim.h")
  val pwrBaseDim16MxFPConfig = pwrBase(16)
  val pwrBaseDim32MxFPConfig = pwrBase(32)
  val pwrFlexDim16MxFPConfig = pwrBase(16).copy(mx_flex_scales = true,
    headerFileName = "gemmini_params_pwr_defer_flex_dim16.h")

  // Dual-Gemmini tile (16x16 on custom3 + 8x8 on custom2): FP4 sym (mode0), E4M3 single x FP4 (mode6), E4M3 single sym (mode8)
  val a8w4Mx = MxConfig(fp4E4M3, fp4E4M3, productFormat = MxFormat.Custom(4, 4),
    modesOverride = Some(List(mode0, mode6, mode8)),
    inActBusWidth = 8, inWeiBusWidth = 8, expAdderWidths = Seq(4, 4, 4, 4))
  private def dual(c: MxCfg, op: OpcodeSet, hdr: String): MxCfg =
    vpu(sym(c, e4m3s, a8w4Mx).copy(lut = None, opcodes = op, headerFileName = hdr, acc_banks = 2,
      cmd_queue_entries = 256, reservation_station_entries_st = 64))  // deep cmd FIFO: one Gemmini never blocks the other
  val a8w4Dim16MxFPConfig = dual(standaloneMxFPConfig, OpcodeSet.custom3, "gemmini_params_a8w4_dim16.h")
  val a8w4Dim8MxFPConfig = dual(dim8MxFPConfig, OpcodeSet.custom2, "gemmini_params_a8w4_dim8.h")
}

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
