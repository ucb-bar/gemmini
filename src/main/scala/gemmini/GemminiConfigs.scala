
package gemmini

import scala.math.{max, pow, sqrt}
import chisel3._
import chisel3.util._
import freechips.rocketchip.tile._

sealed abstract trait GemminiMemCapacity
case class CapacityInKilobytes(kilobytes: Int) extends GemminiMemCapacity
case class CapacityInMatrices(matrices: Int) extends GemminiMemCapacity

case class ScaleArguments[T <: Data, U <: Data](scale_func: (T, U) => T, latency: Int, multiplicand_t: U,
                                                num_scale_units: Int,
                                                identity: String="0", c_str: String="ROUNDING_RIGHT_SHIFT(x, scale)")

case class GemminiArrayConfig[T <: Data : Arithmetic, U <: Data, V <: Data](
                                                                             opcodes: OpcodeSet = OpcodeSet.custom3,

                                                                             inputType: T,
                                                                             weightType: T,
                                                                             accType: T,
                                                                             weightStorageType: T,
                                                                             inputStorageType: T,
                                                                             accStorageType: T,
                                                                             spatialArrayInputType: T,
                                                                             spatialArrayWeightType: T,
                                                                             spatialArrayOutputType: T,

                                                                             dataflow: Dataflow.Value = Dataflow.BOTH,
                                                                             // Empty => default to accType for every mesh row (see meshProdPrecision / meshAccPrecision)
                                                                             meshProdPrecisionList : Seq[T] = Seq(),
                                                                             meshAccPrecisionList : Seq[T] = Seq(),

                                                                             tileRows: Int = 1,
                                                                             tileColumns: Int = 1,
                                                                             meshRows: Int = 16,
                                                                             meshColumns: Int = 16,

                                                                             ld_queue_length: Int = 8,
                                                                             st_queue_length: Int = 2,
                                                                             ex_queue_length: Int = 8,

                                                                             reservation_station_entries_ld: Int = 8,
                                                                             reservation_station_entries_st: Int = 4,
                                                                             reservation_station_entries_ex: Int = 16,
                                                                             cmd_queue_entries: Int = 2,  // RoCC command FIFO in front of the loop unrollers / RS

                                                                             sp_banks: Int = 4, // TODO support one-bank designs
                                                                             sp_singleported: Boolean = false,
                                                                             sp_capacity: GemminiMemCapacity = CapacityInKilobytes(256),
                                                                             spad_read_delay: Int = 4,

                                                                             acc_banks: Int = 2,
                                                                             acc_singleported: Boolean = false,
                                                                             acc_sub_banks: Int = -1,
                                                                             acc_capacity: GemminiMemCapacity = CapacityInKilobytes(64),
                                                                             acc_latency: Int = 2,

                                                                             scaleSize: Int = 32,

                                                                             dma_maxbytes: Int = 64, // TODO get this from cacheblockbytes
                                                                             dma_buswidth: Int = 128, // TODO get this from SystemBusKey
                                                                             spad_writer_dma_width: Int = 512,
                                                                             max_spad_writer_bytes: Int = 64,

                                                                             shifter_banks: Int = 1, // TODO add separate parameters for left and up shifter banks

                                                                             aligned_to: Int = 1, // TODO we should align to inputType and accType instead

                                                                             mvin_scale_args: Option[ScaleArguments[T, U]] = None,
                                                                             mvin_scale_acc_args: Option[ScaleArguments[T, U]] = None,
                                                                             mvin_scale_shared: Boolean = false,
                                                                             acc_scale_args: Option[ScaleArguments[T, V]] = None,

                                                                             acc_read_full_width: Boolean = true,
                                                                             acc_read_small_width: Boolean = true,
                                                                             use_dedicated_tl_port: Boolean = true,

                                                                             tlb_size: Int = 4,
                                                                             use_tlb_register_filter: Boolean = true,
                                                                             max_in_flight_mem_reqs: Int = 16,
                                                                             // MX only: LoopMatmul parks a precision-switch config_ex so the next loop's loads overlap the running loop
                                                                             overlap_mx_format_switch: Boolean = true,

                                                                             ex_read_from_spad: Boolean = true,
                                                                             ex_read_from_acc: Boolean = true,
                                                                             ex_write_to_spad: Boolean = true,
                                                                             ex_write_to_acc: Boolean = true,

                                                                             hardcode_d_to_garbage_addr: Boolean = false,
                                                                             use_shared_tlb: Boolean = true,

                                                                             tile_latency: Int = 0,
                                                                             mesh_output_delay: Int = 1,
                                                                             // clock-gate the mesh wrapper's systolic skew / control chains and the mesh output delay registers
                                                                             // while no row is in flight (enable-based; Genus infers the ICGs). Functionally invisible.
                                                                             mesh_clock_gating: Boolean = true,
                                                                             // clock-gate the accumulator's write pipeline and shared adder pipeline behind their valids
                                                                             acc_clock_gating: Boolean = true,

                                                                             use_tree_reduction_if_possible: Boolean = true,

                                                                             num_counter: Int = 8,

                                                                             has_training_convs: Boolean = true,
                                                                             has_max_pool: Boolean = true,
                                                                             has_nonlinear_activations: Boolean = true,
                                                                             has_dw_convs: Boolean = true,
                                                                             has_normalizations: Boolean = false,
                                                                             has_first_layer_optimizations: Boolean = true,
                                                                             has_loop_conv: Boolean = true,
                                                                             // Instantiation gates for units the MX matmul flow does not use (false = not built).
                                                                             has_im2col: Boolean = true,
                                                                             has_transposer: Boolean = true,          // AlwaysOutTransposer + TransposePreloadUnroller
                                                                             has_acc_mvin: Boolean = true,            // mvin into the accumulator (bias path)
                                                                             has_vpu: Boolean = false,                // BF16 vector engine on the scratchpad (VPU_EXEC)
                                                                             vpu_params: gemmini.vpu.VpuParams = gemmini.vpu.VpuParams(),  // VPU count, lanes, optional fused ops
                                                                             has_spad_requant: Boolean = true,        // SPAD_REQUANT: spad BF16 tile -> MxRequantizer (MX + requantizer only)
                                                                             has_loop_retire_counter: Boolean = false, // Radiance: count of fully retired LOOP_WS (retire_io), read over MMIO

                                                                             use_firesim_simulation_counters: Boolean = false,

                                                                             use_shared_ext_mem: Boolean = false,
                                                                             use_tl_ext_mem: Boolean = false,
                                                                             tl_ext_mem_base: BigInt = 0,
                                                                             clock_gate: Boolean = false,

                                                                             scale_mem: Option[GemminiScalingFactorMemConfig] = None,
                                                                             requantizer: Option[GemminiRequantizerConfig] = None,
                                                                             lut: Option[GemminiLUTConfig] = None,
                                                                             use_mx_scaling: Boolean = false,
                                                                             mx_flex_scales: Boolean = false,   // runtime eXmY block-scale formats (MX_SCALE_FMT)
                                                                             testConfig: Boolean = false,
                                                                             headerFileName: String = "gemmini_params.h",
                                                                             // Two DMA read lanes (two BeatMergers, two mvin write paths) and a two-row (2 x spad row)
                                                                             // write port per scratchpad bank: two responses drain at once, and rows 2k / 2k+1 written
                                                                             // in the same cycle merge into one Put. Shared TL scratchpad (use_tl_ext_mem) only.
                                                                             dma_dual_lane: Boolean = false,
                                                                             // Load DMA response buffer: a queue in front of the beat mergers that holds every read
                                                                             // beat the DMA can have outstanding (max_in_flight_mem_reqs x beats per request), so the
                                                                             // DMA never backpressures TileLink D. Without it a slow scratchpad drain stalls the shared
                                                                             // L2-slice response queues and starves the other clusters' DMAs behind it.
                                                                             dma_resp_buffer: Boolean = false,
                                                                             // Load DMA line gather (LineGather): 64 B read responses for DRAM rows 4m .. 4m+3 of an mvin
                                                                             // are collected and written as whole 64 B shared-memory lines (4 scratchpad rows, one per
                                                                             // response, for each of the response's 4 column blocks), 4 rows per cycle instead of 1. Other
                                                                             // responses (incl. pixel-repeated ones) take the normal BeatMerger path. Shared TL
                                                                             // scratchpad, no mvin scaling; replaces dma_dual_lane.
                                                                             dma_line_gather: Boolean = false,
                                                                             dma_line_gather_slots: Int = 32,
                                                                             dma_line_gather_timeout: Int = 256
                                                       ) {
  // scratchpad rows per shared-memory write (Put): 4 with the line gather, 2 with the dual-lane DMA, else 1
  def spad_write_rows: Int = if (dma_line_gather) 4 else if (dma_dual_lane) 2 else 1
  // Deprojected operand-row width: sized to the wider of the two operands so an asymmetric build whose
  // activation (inputType) is wider than its weight still fits (symmetric/weight-wide builds unchanged).
  val sp_width = meshColumns * tileColumns * (weightType.getWidth max inputType.getWidth)
  val sp_width_projected = meshColumns * tileColumns * weightStorageType.getWidth
  val sp_bank_entries = sp_capacity match {
    case CapacityInKilobytes(kb) => kb * 1024 * 8 / (sp_banks * sp_width_projected)
    case CapacityInMatrices(ms) => ms * meshRows * tileRows / sp_banks
  }
  val acc_bank_entries = acc_capacity match {
    case CapacityInKilobytes(kb) => kb * 1024 * 8 / (acc_banks * meshColumns * tileColumns * accType.getWidth)
    case CapacityInMatrices(ms) => ms * meshRows * tileRows / acc_banks
  }
  require (!acc_singleported || (acc_sub_banks <= 4 && isPow2(acc_sub_banks)))

  val meshAccPrecision: Seq[T] =
    if (meshAccPrecisionList.isEmpty) Seq.fill(meshRows)(accType) else meshAccPrecisionList
  val meshProdPrecision: Seq[T] =
    if (meshProdPrecisionList.isEmpty) meshAccPrecision else meshProdPrecisionList
  require(meshAccPrecision.length == meshRows && meshProdPrecision.length == meshRows)

  val local_addr_t = new LocalAddr(sp_banks, sp_bank_entries, acc_banks, acc_bank_entries)

  val mvin_scale_t = mvin_scale_args match {
    case Some(ScaleArguments(_, _, t, _, _, _)) => t
    case None => Bool() // TODO replace this with UInt(0.W)
  }

  val mvin_scale_acc_t = mvin_scale_acc_args match {
    case Some(ScaleArguments(_, _, t, _, _, _)) => t
    case None => Bool() // TODO replace this with UInt(0.W)
  }

  val mvin_scale_t_bits = mvin_scale_t.getWidth max mvin_scale_acc_t.getWidth
  val mvin_scale_same = (mvin_scale_args.isEmpty && mvin_scale_acc_args.isEmpty) || mvin_scale_shared

  // If the user doesn't specify an "acc_scale_args", then for now, we will still say in the header file that
  // acc_scale_t is Float32. TODO: don't put an acc_scale_t in the header file at all if the user doesn't specify one
  val acc_scale_t = acc_scale_args match {
    case Some(args) => args.multiplicand_t
    case None => Float(8, 24)
  }

  val acc_scale_t_bits = acc_scale_t.getWidth

  val acc_scale_identity = acc_scale_args match {
    case Some(args) => args.identity
    case None => "0"
  }

  val acc_scale_c_str = acc_scale_args match {
    case Some(args) => args.c_str
    case None => "(x)"
  }

  val acc_scale_func = acc_scale_args match {
    case Some(args) => args.scale_func
    case None => (t: T, _: V) => t
  }

  val acc_scale_num_units = acc_scale_args match {
    case Some(args) => args.num_scale_units
    case None => -1
  }

  val acc_scale_latency = acc_scale_args match {
    case Some(args) => args.latency
    case None => 1
  }
  assert(acc_scale_latency > 0)

  // MX: cols sized for the 8-bit code the DMA moves (narrower than the mesh lane); rows up to a 2*DIM quad tile
  private val min_elem_bytes = if (use_mx_scaling) (Seq(weightType, inputStorageType, weightStorageType).map(_.getWidth).min / 8) max 1
                               else inputType.getWidth / 8
  private val max_rows = (if (use_mx_scaling) 2 else 1) * meshRows * tileRows
  val mvin_cols_bits = log2Up(((dma_maxbytes / min_elem_bytes) max (meshColumns * tileColumns)) + 1)
  val mvin_rows_bits = log2Up(max_rows + 1)
  val mvout_cols_bits = log2Up(((dma_maxbytes / min_elem_bytes) max (meshColumns * tileColumns)) + 1)
  val mvout_rows_bits = log2Up(max_rows + 1)

  val load_states = 3
  val block_stride_bits = 16 min (log2Up(acc_banks * acc_bank_entries) max log2Up(sp_banks * sp_bank_entries))

  val a_stride_bits = 16 min (log2Up(acc_banks * acc_bank_entries) max log2Up(sp_banks * sp_bank_entries))
  val c_stride_bits = 16 min (log2Up(acc_banks * acc_bank_entries) max log2Up(sp_banks * sp_bank_entries))

  val pixel_repeats_bits = 8 min log2Up(meshColumns * tileColumns + 1)

  val hasIm2Col = false

  val tree_reduction = use_tree_reduction_if_possible && dataflow == Dataflow.WS && tileRows > 1

  val is_dummy = inputType.isInstanceOf[DummySInt]

  //==========================================================================
  // sanity check mesh size
  //==========================================================================
  val BLOCK_ROWS = tileRows * meshRows
  val BLOCK_COLS = tileColumns * meshColumns
  require(BLOCK_ROWS == BLOCK_COLS, "BLOCK_ROWS != BLOCK_COLS!")

  val DIM             = BLOCK_ROWS
  val LOG2_DIM        = log2Up(DIM)
  val LOG2_DIM_COUNT  = log2Up(DIM + 1)
  require(DIM >= 2, "the systolic array must have DIM of at least 2")
  require(!use_mx_scaling || scaleSize % DIM == 0, "mx block size needs to be multiple of DIM")
  lazy val mxGeom = MxGeom(DIM, scaleSize)
  // FP6 listed as a format: always runs at the E4M3-single rate (widened); quad rate also needs the LUT
  lazy val mx_fp6_direct: Boolean = use_mx_scaling && ((spatialArrayInputType, spatialArrayWeightType) match {
    case (a: MxFloat, w: MxFloat) => val pe = MxFloat.peConfig(a, w)
      (pe.actFormats ++ pe.weiFormats).contains(mxgen.MxFormat.FP6_E3M2)
    case _ => false })
  // MX acc row = 2 C rows x 2R cols: at least one 32-wide MX block per C row at every DIM (DIM < 16 adds writes)
  if (use_mx_scaling) require(2 * mxGeom.R >= scaleSize,
    s"MX acc rows must hold >= $scaleSize cols per C row, got ${2 * mxGeom.R} at DIM $DIM")
  val spad_requant_en = has_spad_requant && use_mx_scaling && requantizer.isDefined
  if (use_mx_scaling && requantizer.isDefined) {
    require(Seq(4, 8, 16, 32).contains(DIM) && scaleSize == 32, s"MX supports DIM 4/8/16/32 with block 32, got DIM $DIM block $scaleSize")
    require(tileRows == 1 && tileColumns == 1, "MX assumes 1x1 PE tiles")
  }

  //==========================================================================
  // cisc-gemmini miscellaneous constants (some redundant with above)
  //==========================================================================
  val res_max_per_type = max(reservation_station_entries_ld,
                         max(reservation_station_entries_st, reservation_station_entries_ex))
  val reservation_station_entries      = res_max_per_type * 3
  val ROB_ENTRIES      = reservation_station_entries
  val ROB_ID_WIDTH     = 2 + log2Up(res_max_per_type)
  val LOG2_ROB_ENTRIES = ROB_ID_WIDTH
  // assuming 3 queues (load/store/execute), enum takes 2 bits

  //==========================================================================
  // cisc-gemmini hardware-specific compile-time global constants
  //==========================================================================

  val cisc_dim = (meshRows * tileRows) / 2

  val ITYPE_BITS       = inputType.getWidth
  val ITYPE_BYTES      = (inputStorageType.getWidth+cisc_dim-1) / cisc_dim
  val LOG2_ITYPE_BYTES = if(ITYPE_BYTES <= 1) 0 else log2Up(ITYPE_BYTES)

  val OTYPE_BITS       = accType.getWidth
  val LOG2_OTYPE_BITS  = log2Up(OTYPE_BITS)
  val OTYPE_BYTES      = (accType.getWidth+cisc_dim-1) / cisc_dim
  val LOG2_OTYPE_BYTES = if(OTYPE_BYTES <= 1) 0 else log2Up(OTYPE_BYTES)

  val SP_BANKS        = sp_banks
  val SP_BANK_ROWS    = sp_bank_entries
  val SP_ROWS         = SP_BANKS * SP_BANK_ROWS
  val LOG2_SP_ROWS    = log2Up(SP_ROWS)

  val ACC_BANKS       = acc_banks
  val ACC_BANK_ROWS   = acc_bank_entries
  val ACC_ROWS        = ACC_BANKS * ACC_BANK_ROWS
  val LOG2_ACC_ROWS   = log2Up(ACC_ROWS)

  val MNK_BYTES                   = Int.MaxValue / DIM  // TODO: upper bound?
  val LOG2_MNK_BYTES              = log2Up(MNK_BYTES)
  val MNK_BYTES_PER_TILE_ROW      = MNK_BYTES * DIM
  val LOG2_MNK_BYTES_PER_TILE_ROW = log2Up(MNK_BYTES_PER_TILE_ROW)
  val TILE_IDX                    = MNK_BYTES / (DIM / cisc_dim)
  val LOG2_TILE_IDX               = log2Up(TILE_IDX)

  //--------------------------------------------------------------------------
  val I_TILE_BYTE_WIDTH = DIM * ((inputStorageType.getWidth+cisc_dim-1) / cisc_dim)
  val O_TILE_BYTE_WIDTH = DIM * ((accType.getWidth+cisc_dim-1) / cisc_dim)
  val I_TILE_BYTE_WIDTH_LOG2 = log2Up(I_TILE_BYTE_WIDTH)
  val O_TILE_BYTE_WIDTH_LOG2 = log2Up(O_TILE_BYTE_WIDTH)
  require(pow(2,I_TILE_BYTE_WIDTH_LOG2) == I_TILE_BYTE_WIDTH,
    s"I_TILE_BYTE_WIDTH is not power of 2: $I_TILE_BYTE_WIDTH")
  require(pow(2,O_TILE_BYTE_WIDTH_LOG2) == O_TILE_BYTE_WIDTH,
    s"O_TILE_BYTE_WIDTH is not power of 2: $O_TILE_BYTE_WIDTH")

  val GBL_B_SP_ROW_ADDR_1 = (SP_BANKS * SP_BANK_ROWS) - 2*DIM
  val GBL_B_SP_ROW_ADDR_2 = (SP_BANKS * SP_BANK_ROWS) - 1*DIM

  val USABLE_SP_TILES = (SP_ROWS / DIM) - 2
  val TOTAL_ACC_TILES = (ACC_ROWS / DIM)
  val SQRT_ACC_TILES = sqrt(TOTAL_ACC_TILES).toInt
  assert(USABLE_SP_TILES >= TOTAL_ACC_TILES, 
    s"SP_TILES($USABLE_SP_TILES) + 2 < ACC_TILES($TOTAL_ACC_TILES)")

  // prioritize sizes that cause the output-group to be further from square
  val OG_HEIGHT_MAP = (1 to TOTAL_ACC_TILES).sortWith((h1, h2) => {
    (h1 - SQRT_ACC_TILES).abs > (h2 - SQRT_ACC_TILES).abs
  })

  val BYTE_ROWS_PER_TILE = DIM

  //==========================================================================
  // other stuff
  //==========================================================================

  require(num_counter < 256, "Number of counters cannot exceed 256")

  require(isPow2(sp_bank_entries), "each SRAM bank must have a power-of-2 rows, to simplify address calculations") // TODO remove this requirement
  require(sp_bank_entries % (meshRows * tileRows) == 0, "the number of rows in a bank must be a multiple of the dimensions of the systolic array")
  require(meshColumns * tileColumns == meshRows * tileRows, "the systolic array must be square") // TODO remove this requirement
  require(meshColumns * tileColumns >= 2, "the systolic array must have a dimension of at least 2") // TODO remove this requirement
  require(isPow2(meshColumns * tileColumns), "the systolic array's dimensions must be powers of 2") // TODO remove this requirement
  require(use_mx_scaling || inputType.getWidth == weightType.getWidth)
  require(use_mx_scaling || (inputStorageType.getWidth == inputType.getWidth && weightStorageType.getWidth == weightType.getWidth &&
    accStorageType.getWidth == accType.getWidth), "storage types must equal the base types without MX")
  require(acc_bank_entries % (meshRows * tileRows) == 0, "the number of rows in an accumulator bank must be a multiple of the dimensions of the systolic array")
  require(!dma_line_gather || (!dma_dual_lane && use_tl_ext_mem && mvin_scale_args.isEmpty),
    "dma_line_gather: shared TL scratchpad, no dual lane, no mvin scaling")
  require(!mvin_scale_shared || (mvin_scale_shared && mvin_scale_args.isDefined && mvin_scale_acc_args.isEmpty && inputStorageType.getWidth == accType.getWidth)) // TODO is there a better way to check whether inputType and accType are the same?
  require((mvin_scale_args.isEmpty || mvin_scale_acc_args.isEmpty) || (mvin_scale_t.getWidth == mvin_scale_acc_t.getWidth), "currently, the mvin scale types for both the srams and the accumulator must have the same width") // TODO remove this requirement

  def generateHeader(guard: String = "GEMMINI_PARAMS_H"): String = {
    // Returns the (min,max) values for a dataType
    def limitsOfDataType(dataType: Data): (String, String) = {
      assert(dataType.getWidth <= 32) // Above 32 bits, we need to append UL to the number, which isn't done yet

      dataType match {
        case dt: SInt => ("-" + BigInt(2).pow(dt.getWidth - 1).toString, BigInt(2).pow(dt.getWidth - 1).-(1).toString)
        case dt: DummySInt => ("-" + BigInt(2).pow(dt.getWidth - 1).toString, BigInt(2).pow(dt.getWidth - 1).-(1).toString)
        case dt: Float =>
          (dt.expWidth, dt.sigWidth) match {
            case (8, 24) => (scala.Float.MinValue.toString, scala.Float.MaxValue.toString)
            case (11, 53) => (scala.Double.MinValue.toString, scala.Double.MaxValue.toString)
            case (e, s) => (((Range(-1,-(s),-1).map(-Math.pow(2, _)).foldLeft(-1.0)(_ + _)) * Math.pow(2, Math.pow(2, e - 1) - 1)).toString, ((Range(-1,-(s),-1).map(Math.pow(2, _)).foldLeft(1.0)(_ + _)) * Math.pow(2, Math.pow(2, e - 1) - 1)).toString)
          }
        case dt => ("0", BigInt(2).pow(dt.getWidth).-(1).toString)
        // case _ => throw new IllegalArgumentException(s"Data type $dataType is unknown")
      }
    }

    def c_type(dataType: Data): String = {
      dataType match {
        case dt: SInt => s"int${dt.getWidth}_t"
        case dt: DummySInt => s"int${dt.getWidth}_t"
        case dt: Float =>
          (dt.expWidth, dt.sigWidth) match {
            case (8, 24) => "float"
            case (11, 53) => "double"
            case (e, s) => s"uint" + (Math.pow(2, Math.ceil(Math.log(e + s)/Math.log(2.0)))).toInt.toString + s"_t"
          }
        case dt => s"uint${dt.getWidth}_t"
      }
    }

    def full_c_type(dataType: Data): String = {
      dataType match {
        case _: UInt => "uint64_t"
        case _: SInt => "int64_t"
        case _: DummySInt => "int64_t"
        case _: Float => "double"
        case _ => "uint64_t"
      }
    }

    assert(tileColumns*meshColumns == tileRows*meshRows)
    // MX formats use non-standard element widths (fp4=4, fp6=6); keep the original check for non-MX.
    if (!use_mx_scaling) {
      assert(Set(8, 16, 32, 64).contains(inputType.getWidth))
      // assert(Set(8, 16, 32, 64).contains(outputType.getWidth))
      assert(Set(8, 16, 32, 64).contains(accType.getWidth))
    }

    val header = new StringBuilder()
    header ++= s"#ifndef $guard\n"
    header ++= s"#define $guard\n\n"

    header ++= s"#include <stdint.h>\n"
    header ++= s"#include <limits.h>\n\n"

    val opcodeid = Seq(
      OpcodeSet.custom0, OpcodeSet.custom1, OpcodeSet.custom2, OpcodeSet.custom3
    ).indexWhere(o => o.opcodes(0).litValue == opcodes.opcodes(0).litValue)
    println(opcodeid, opcodes.opcodes)
    require (opcodeid != -1 && opcodes.opcodes.size == 1)
    header ++= s"#define XCUSTOM_ACC $opcodeid\n"

    header ++= s"#define DIM ${tileColumns*meshColumns}\n"
    header ++= s"#define ADDR_LEN 32\n"
    header ++= s"#define BANK_NUM $sp_banks\n"
    header ++= s"#define BANK_ROWS $sp_bank_entries\n"
    // VPU_EXEC / SPAD_REQUANT row-address field width (gemmini.vpu.VpuCmd.fieldW): 14, 15 at DIM=8
    header ++= s"#define SPAD_ROW_ADDR_BITS ${gemmini.vpu.VpuCmd.fieldW(log2Up(sp_banks * sp_bank_entries))}\n"
    header ++= s"#define ACC_ROWS ${acc_banks * acc_bank_entries}\n" // TODO add ACC_BANKS as well
    lut.foreach(l => header ++= s"#define LUT_W_CODEBOOKS ${l.numEntries.head}\n")   // weight codebooks (2 loop halves)
    if (mx_flex_scales) header ++= "#define MX_FLEX_SCALES\n"

    val max_bytes = 64
    header ++= s"#define MAX_BYTES $max_bytes\n"

    if (tileColumns*meshColumns*weightStorageType.getWidth/8 <= max_bytes) {
      header ++= s"#define MAX_BLOCK_LEN (MAX_BYTES/(DIM*${weightStorageType.getWidth/8}))\n"
    } else {
      header ++= s"#define MAX_BLOCK_LEN 1\n"
    }

    if (tileColumns*meshColumns*accType.getWidth/8 <= max_bytes) {
      header ++= s"#define MAX_BLOCK_LEN_ACC (MAX_BYTES/(DIM*${accType.getWidth / 8}))\n\n"
    } else {
      header ++= s"#define MAX_BLOCK_LEN_ACC 1\n\n"
    }

    // Datatype of the systolic array
    val limits = limitsOfDataType(weightType)
    header ++= s"typedef ${c_type(inputStorageType)} elem_t;\n"
    if (inputType.isInstanceOf[MxFloat] || inputType.isInstanceOf[Float] && !((inputType.asInstanceOf[Float].expWidth, inputType.asInstanceOf[Float].sigWidth) == (8, 24) || (inputType.asInstanceOf[Float].expWidth, inputType.asInstanceOf[Float].sigWidth) == (11, 53)))
    {
      header ++= "#define ELEM_T_IS_LOWPREC_FLOAT\n"
      header ++= s"static const float elem_t_max = ${limits._2};\n"
      header ++= s"static const float elem_t_min = ${limits._1};\n"
    } else {
      header ++= s"static const elem_t elem_t_max = ${limits._2};\n"
      header ++= s"static const elem_t elem_t_min = ${limits._1};\n"
    }
    header ++= s"typedef ${c_type(accType)} acc_t;\n"
    header ++= s"typedef ${full_c_type(inputType)} full_t;\n\n"

    if (inputType.isInstanceOf[MxFloat]) {
      header ++= "#define ELEM_T_IS_FLOAT\n"
      header ++= s"#define ELEM_T_EXP_BITS ${inputType.asInstanceOf[MxFloat].expWidth}\n"
      header ++= s"#define ELEM_T_SIG_BITS ${inputType.asInstanceOf[MxFloat].sigWidth}\n"
      header ++= s"#define ACC_T_EXP_BITS ${accType.asInstanceOf[MxFloat].expWidth}\n"
      header ++= s"#define ACC_T_SIG_BITS ${accType.asInstanceOf[MxFloat].sigWidth}\n"
      header ++= s"typedef ${c_type(UInt(inputStorageType.getWidth.W))} elem_t_bits;\n"
      header ++= s"typedef ${c_type(UInt(accType.getWidth.W))} acc_t_bits;\n\n"
    }

    if (inputType.isInstanceOf[Float]) {
      header ++= "#define ELEM_T_IS_FLOAT\n"
      header ++= s"#define ELEM_T_EXP_BITS ${inputType.asInstanceOf[Float].expWidth}\n"
      header ++= s"#define ELEM_T_SIG_BITS ${inputType.asInstanceOf[Float].sigWidth}\n"
      header ++= s"#define ACC_T_EXP_BITS ${accType.asInstanceOf[Float].expWidth}\n"
      header ++= s"#define ACC_T_SIG_BITS ${accType.asInstanceOf[Float].sigWidth}\n"
      header ++= s"typedef ${c_type(UInt(inputType.getWidth.W))} elem_t_bits;\n"
      header ++= s"typedef ${c_type(UInt(accType.getWidth.W))} acc_t_bits;\n\n"
    }

    if (mvin_scale_args.isDefined) {
      header ++= "#define HAS_MVIN_SCALE\n"
      header ++= s"typedef ${c_type(mvin_scale_args.get.multiplicand_t)} scale_t;\n"
      header ++= s"typedef ${c_type(UInt(mvin_scale_args.get.multiplicand_t.getWidth.W))} scale_t_bits;\n\n"
    } else {
      header ++= s"typedef int32_t scale_t;\n"
      header ++= s"typedef uint32_t scale_t_bits;\n\n"
    }

    if (mvin_scale_acc_args.isDefined) {
      header ++= "#define HAS_MVIN_ACC_SCALE\n"
      header ++= s"typedef ${c_type(mvin_scale_acc_args.get.multiplicand_t)} scale_acc_t;\n"
      header ++= s"typedef ${c_type(UInt(mvin_scale_acc_args.get.multiplicand_t.getWidth.W))} scale_acc_t_bits;\n\n"
    } else {
      header ++= s"typedef int32_t scale_acc_t;\n"
      header ++= s"typedef uint32_t scale_acc_t_bits;\n\n"
    }

    header ++= s"typedef ${c_type(acc_scale_t)} acc_scale_t;\n"
    header ++= s"typedef ${c_type(UInt(acc_scale_t_bits.W))} acc_scale_t_bits;\n\n"

    // Gates compilation of the MX (FP4/FP6/FP8) tests, which redefine elem_t
    // and assume the MX datapath. See bareMetalC/Makefile.
    if (use_mx_scaling) {
      header ++= s"#define HAS_MX_SCALING\n\n"
      def precs(ps: Seq[T]): String = ps.map {
        case p: MxFloat => s"{${p.expWidth},${p.sigWidth - 1}}"
        case p: Float => s"{${p.expWidth},${p.sigWidth - 1}}"
        case p => throw new IllegalArgumentException(s"mesh precision $p is not a float")
      }.mkString("{", ",", "}")
      header ++= "// Per mesh row {exp bits, frac bits} of the product and accumulator; the MX goldens are generated from these.\n"
      header ++= s"#define MESH_PROD_PRECISION ${precs(meshProdPrecision)}\n"
      header ++= s"#define MESH_ACC_PRECISION ${precs(meshAccPrecision)}\n\n"
    }

    header ++= s"#define row_align(blocks) __attribute__((aligned(blocks*DIM*sizeof(elem_t))))\n"
    header ++= s"#define row_align_acc(blocks) __attribute__((aligned(blocks*DIM*sizeof(acc_t))))\n\n"

    val mvin_scale_identity = mvin_scale_args match {
      case Some(ScaleArguments(_, _, _, _, identity, _)) => identity
      case None => "0"
    }
    header ++= s"#define MVIN_SCALE_IDENTITY $mvin_scale_identity\n\n"
    header ++= s"#define ACC_SCALE_IDENTITY ${acc_scale_identity}\n\n"

    if (inputType.isInstanceOf[Float]) {
      header ++= """#define ROUNDING_RIGHT_SHIFT(x, shift) \
    ((x) / (1 << (shift)))"""
      header ++= "\n\n"
    } else {
      header ++= """// Rounding right shift equation: https://riscv.github.io/documents/riscv-v-spec/#_vector_fixed_point_rounding_mode_register_vxrm
#define ROUNDING_RIGHT_SHIFT(x, shift) \
    ((shift) > 0 ? (((x) >> (shift)) + \
        (((shift) == 0 ? 0 : (((x) >> ((shift)-1)) & 1)) & \
             ((((shift) <= 1 ? 0 : ((x) & ((1 << ((shift)-1)) - 1))) != 0) | (((x) >> (shift)) & 1)))) : ((x) << (-(shift))))"""
      header ++= "\n\n"
    }

    header ++= """#ifdef __cplusplus
                 |#define SAME_TYPE(x) decltype(x)
                 |#else
                 |#define SAME_TYPE(x) typeof(x)
                 |#endif
                 |
                 |#define ROUND_NEAR_EVEN(x) \
                 |    ({ const SAME_TYPE(x) x_ = (x); \
                 |         const long long i = x_; \
                 |         const long long next = x_ < 0 ? x_ - 1 : x_ + 1; \
                 |         SAME_TYPE(x) rem = x_ - i; \
                 |         rem = rem < 0 ? -rem : rem; \
                 |         SAME_TYPE(x) result = rem < 0.5 ? i : (rem > 0.5 ? next : ( \
                 |                     i % 2 == 0 ? i : next)); \
                 |         result; })
                 |""".stripMargin
    header ++= "\n"

    header ++= """// Rounding right shift equation: https://riscv.github.io/documents/riscv-v-spec/#_vector_fixed_point_rounding_mode_register_vxrm
#define ROUNDING_RIGHT_SHIFT_BITS(x, shift) \
((shift) > 0 ? (((x) >> (shift)) + \
    (((shift) == 0 ? 0 : (((x) >> ((shift)-1)) & 1)) & \
         ((((shift) <= 1 ? 0 : ((x) & ((1 << ((shift)-1)) - 1))) != 0) | (((x) >> (shift)) & 1)))) : ((x) << (-(shift))))"""
    header ++= "\n\n"

    header ++= """#define ACC_SCALE(x, scale) \
"""
    header ++= s"    ${acc_scale_c_str}"
    header ++= "\n\n"

    if (mvin_scale_args.isDefined) {
      header ++=
        s"""#define MVIN_SCALE(x, scale) \\
    ${mvin_scale_args.get.c_str}"""
      header ++= "\n\n"
    } else {
      header ++=
        s"""#define MVIN_SCALE(x, scale) (x)"""
      header ++= "\n\n"
    }

    if (mvin_scale_acc_args.isDefined) {
      header ++=
        s"""#define MVIN_SCALE_ACC(x, scale) \\
    ${mvin_scale_acc_args.get.c_str}"""
      header ++= "\n\n"
    } else {
      header ++=
        s"""#define MVIN_SCALE_ACC(x, scale) (x)"""
      header ++= "\n\n"
    }

    if (acc_scale_t.isInstanceOf[Float]) {
      header ++= "#define ACC_SCALE_T_IS_FLOAT\n"
      header ++= s"#define ACC_SCALE_EXP_BITS ${acc_scale_t.asInstanceOf[Float].expWidth}\n"
      header ++= s"#define ACC_SCALE_SIG_BITS ${acc_scale_t.asInstanceOf[Float].sigWidth}\n\n"
    }

    if (acc_read_small_width)
      header ++= s"#define ACC_READ_SMALL_WIDTH\n"
    if (acc_read_full_width)
      header ++= s"#define ACC_READ_FULL_WIDTH\n"
    header ++= s"\n"

    if (has_first_layer_optimizations) {
      header ++= "#define HAS_FIRST_LAYER_OPTIMIZATIONS\n\n"
    }

    if (has_normalizations) {
      header ++= "#define HAS_NORMALIZATIONS\n"
      header ++= "#define NORM_STAT_IDS 2\n\n"
    }

    header ++= s"#endif // $guard\n"
    header.toString()
  }

  def headerFilePath: String = {
    val chipyard_directory = "./generators/gemmini/software/gemmini-rocc-tests/include"
    val firesim_directory = "../target-design/chipyard/generators/gemmini/software/gemmini-rocc-tests/include"
    val default_directory = "."

    val in_chipyard = {
      val dir = new java.io.File(chipyard_directory)
      dir.exists() && dir.isDirectory
    }

    val in_firesim = {
      val dir = new java.io.File(firesim_directory)
      dir.exists() && dir.isDirectory
    }

    if (in_chipyard) {
      s"$chipyard_directory/$headerFileName"
    } else if (in_firesim) {
      s"$firesim_directory/$headerFileName"
    } else {
      s"$default_directory/$headerFileName"
    }
  }
}
