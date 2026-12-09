package chipyard

import org.chipsalliance.cde.config.Config

// AXI id width of the DRAM port (default 4).
class WithMemPortIdBits(n: Int) extends Config((site, here, up) => {
  case freechips.rocketchip.subsystem.ExtMem => up(freechips.rocketchip.subsystem.ExtMem).map(m => m.copy(master = m.master.copy(idBits = n)))
})

// ------------------------------
// Configs with Gemmini RoCC
// ------------------------------

// DOC include start: GemminiRocketConfig
class GemminiRocketConfig extends Config(
  new gemmini.DefaultGemminiConfig ++                            // use Gemmini systolic array GEMM accelerator
  new freechips.rocketchip.rocket.WithNHugeCores(1) ++
  new chipyard.config.WithSystemBusWidth(128) ++
  new chipyard.config.AbstractConfig)
// DOC include end: GemminiRocketConfig

class FPGemminiRocketConfig extends Config(
  new gemmini.GemminiFP32DefaultConfig ++                         // use FP32Gemmini systolic array GEMM accelerator
  new freechips.rocketchip.rocket.WithNHugeCores(1) ++
  new chipyard.config.WithSystemBusWidth(128) ++
  new chipyard.config.AbstractConfig)

class LeanGemminiRocketConfig extends Config(
  new gemmini.LeanGemminiConfig ++                                 // use Lean Gemmini systolic array GEMM accelerator
  new freechips.rocketchip.rocket.WithNHugeCores(1) ++
  new chipyard.config.WithSystemBusWidth(128) ++
  new chipyard.config.AbstractConfig)

class LeanGemminiPrintfRocketConfig extends Config(
  new gemmini.LeanGemminiPrintfConfig ++                                 // use Lean Gemmini systolic array GEMM accelerator
  new freechips.rocketchip.rocket.WithNHugeCores(1) ++
  new chipyard.config.WithSystemBusWidth(128) ++
  new chipyard.config.AbstractConfig)

class ReRoCCManyGemminiConfig extends Config(
  new rerocc.WithReRoCC ++
  new gemmini.LeanGemminiConfig ++                              // rerocc tile3 is gemmini
  new gemmini.LeanGemminiConfig ++                              // rerocc tile2 is gemmini
  new gemmini.LeanGemminiConfig ++                              // rerocc tile1 is gemmini
  new gemmini.LeanGemminiConfig ++                              // rerocc tile0 is gemmini
  new freechips.rocketchip.rocket.WithNHugeCores(4) ++           // 4 rocket cores
  new chipyard.config.AbstractConfig)

class GemminiShuttleConfig extends Config(
  new gemmini.DefaultGemminiConfig ++                            // use Gemmini systolic array GEMM accel
  new shuttle.common.WithNShuttleCores ++
  new chipyard.config.AbstractConfig)

// ------------------------------
// MX Gemmini configs
// ------------------------------
import gemmini.{GemminiMxFPConfigs => mx}

// One Rocket core, 128-bit memory bus, default L2
class MxRocket(c: mx.MxCfg, sbusBits: Int = 512) extends Config(
  new gemmini.WithMxFPGemmini(c) ++
  new freechips.rocketchip.rocket.WithNHugeCores(1) ++
  new chipyard.config.WithSystemBusWidth(sbusBits) ++
  new freechips.rocketchip.subsystem.WithEdgeDataBits(128) ++
  new chipyard.config.AbstractConfig)

// One medium BOOM, 2 L2 banks (16 B writes), 2 DRAM channels x 16 B, 256 AXI ids
class WithMxBw2Boom extends Config(
  new boom.v3.common.WithNMediumBooms(1) ++
  new freechips.rocketchip.subsystem.WithNBanks(2) ++
  new chipyard.config.WithInclusiveCacheWriteBytes(16) ++
  new freechips.rocketchip.subsystem.WithNMemoryChannels(2) ++
  new WithMemPortIdBits(8) ++   // SimDRAM holds one read per id
  new chipyard.config.WithSystemBusWidth(512) ++
  new freechips.rocketchip.subsystem.WithEdgeDataBits(128) ++
  new chipyard.config.AbstractConfig)
class MxBw2Boom(c: mx.MxCfg) extends Config(new gemmini.WithMxFPGemmini(c) ++ new WithMxBw2Boom)

// Default: 16x16, FP4 + E3M2 + E4M3, QuantLut, VPU; then one change each
class MxGemminiRocketConfig extends MxRocket(mx.mxDefault)
class MxNoLutGemminiRocketConfig extends MxRocket(mx.mxNoLut)
class MxNoVpuGemminiRocketConfig extends MxRocket(mx.mxNoVpu)
class MxNoFp6GemminiRocketConfig extends MxRocket(mx.mxNoFp6)
class MxNoFp8GemminiRocketConfig extends MxRocket(mx.mxNoFp8)

// Single format
class MxFp4OnlyGemminiRocketConfig extends MxRocket(mx.mxFp4Only)
class MxE3M2OnlyGemminiRocketConfig extends MxRocket(mx.mxE3M2Only)
class MxE4M3OnlyGemminiRocketConfig extends MxRocket(mx.mxE4M3Only, 128)

// All formats {FP4, E3M2, E2M3, E4M3, E5M2}: sym only, or every sym + asym pair
class MxAllGemminiRocketConfig extends MxRocket(mx.mxAll, 128)
class MxAllAsymGemminiRocketConfig extends MxRocket(mx.mxAllAsym, 128)
class MxDim32AllGemminiRocketConfig extends MxRocket(mx.mxDim32All, 128)
class MxDim8AllAsymGemminiRocketConfig extends MxRocket(mx.mxDim8AllAsym, 128)

// BOOM evaluation builds: 32x32, BF16 PE arithmetic, 128 reads in flight
class MxE4M3LutBf16Dim32GemminiBoomBw2IF128Config extends MxBw2Boom(mx.e4m3LutBf16Dim32IF128MxFPConfig)       // E4M3 runtime LUT
class MxE4M3Fp4E3M2LutBf16Dim32GemminiBoomBw2IF128Config extends MxBw2Boom(mx.e4m3Fp4E3M2LutBf16Dim32IF128MxFPConfig)    // + FP4 + E3M2
class MxE4M3Fp4E3M2NoLutBf16Dim32GemminiBoomBw2IF128Config extends MxBw2Boom(mx.e4m3Fp4E3M2NoLutBf16Dim32IF128MxFPConfig) // no QuantLut

// Synthesis / power / FireSim
class MxPwrE4M3Fp4E3M2Dim16GemminiBoomBw2Config extends MxBw2Boom(mx.pwrBaseDim16MxFPConfig)
class MxPwrE4M3Fp4E3M2Dim32GemminiBoomBw2Config extends MxBw2Boom(mx.pwrBaseDim32MxFPConfig)
class MxPwrFlexE4M3Fp4E3M2Dim16GemminiBoomBw2Config extends MxBw2Boom(mx.pwrFlexDim16MxFPConfig)   // + runtime eXmY block scales

// Two MX Gemminis on one BOOM tile: 16x16 (custom3) + 8x8 (custom2)
class MxDualA8W4Dim8GemminiBoomConfig extends Config(
  new gemmini.WithDualMxFPGemmini(mx.a8w4Dim16MxFPConfig, mx.a8w4Dim8MxFPConfig) ++
  new boom.v3.common.WithNMediumBooms(1) ++
  new chipyard.config.WithSystemBusWidth(512) ++
  new freechips.rocketchip.subsystem.WithEdgeDataBits(128) ++
  new chipyard.config.AbstractConfig)

// Hardware from a libgemmini-format YAML (path relative to the chipyard root); mem.bus_bytes sets the system bus
class YamlGemminiRocket(path: String) extends Config(
  new gemmini.WithYamlGemmini(path) ++
  new freechips.rocketchip.rocket.WithNHugeCores(1) ++
  new chipyard.config.WithSystemBusWidth(mx.readYaml(path).busBits) ++
  new freechips.rocketchip.subsystem.WithEdgeDataBits(128) ++
  new chipyard.config.AbstractConfig)
class MxYamlGemminiRocketConfig extends YamlGemminiRocket("generators/gemmini/mxconfigs/mx_d16_allfmtx2_asym_lut_vpu_bus128.yaml")

// BF16 baseline (non-MX Gemmini) on the MX Rocket SoC
class BF16Dim16GemminiRocketConfig extends Config(
  new gemmini.GemminiBF16Dim16BaselineConfig ++
  new freechips.rocketchip.subsystem.WithEdgeDataBits(128) ++
  new freechips.rocketchip.rocket.WithNHugeCores(1) ++
  new chipyard.config.WithSystemBusWidth(512) ++
  new chipyard.config.AbstractConfig)
