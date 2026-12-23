// See README.md for license details.
package gemmini

import chisel3._
import chisel3.util._

// MX operand mode of one tile; it travels with the tile (PE control, mesh tag) so a mode change needs no drain
class MxMode extends Bundle {
  val act_fmt = UInt(2.W)
  val wgt_fmt = UInt(2.W)
  val act_alt = Bool()
  val wgt_alt = Bool()
  val act_quad = Bool()   // a sig4 activation lane holds 2 elements (LUT-deprojected E4M3)
  val wgt_quad = Bool()   // a sig4 weight lane holds 2 elements
  val shared = Bool()   // single x single on the shared acc layout (ex write side only)
}

// per-instruction operand datatype, stamped in program order: {lut, fmt, alt} per operand (lut: codebook enabled)
class MxCmdMode extends Bundle {
  val act = UInt(4.W)
  val wgt = UInt(4.W)
  val shared = Bool()   // mode8 on the shared (quad) acc layout (loop-managed, DIM>=16)
  val slot = UInt(4.W)  // mixed-K loop: the K-block's weight codebook set (up to 16 LUT K-blocks)
  val act_fp6 = UInt(2.W)  // {direct, alt}: direct (no-LUT) FP6, issued as E4M3-single; alt 1 = E2M3
  val wgt_fp6 = UInt(2.W)
  val st_cfg = UInt(2.W)   // host config the store path reads live: {waits for every older store, for older flat ones}
}
object MxCmdMode {
  def code(fmt: UInt, alt: Bool, lut: Bool): UInt = Cat(lut, fmt(1, 0), alt)
  def withLut(c: UInt, lut: Bool): UInt = c | Cat(lut, 0.U(3.W))
  def quad(c: UInt): Bool = c =/= 0.U   // 2 elements/lane: FP6/FP4/E5M2, or any LUT operand
  def lut(c: UInt): Bool = c(3)
  def fmt(c: UInt): UInt = c(2, 1)
  def alt(c: UInt): Bool = c(0)
  // direct FP6 (fmt 1 with uselut = 0): 1 code/byte on the E4M3-single path
  def fp6Direct(fmt: UInt, uselut: Bool): Bool = fmt === 1.U && !uselut
}

class PEControl[T <: Data : Arithmetic](accType: T) extends Bundle {
  val dataflow = UInt(1.W) // TODO make this an Enum
  val propagate = UInt(1.W) // Which register should be propagated (and which should be accumulated)?
  val shift = UInt(log2Up(accType.getWidth).W) // TODO this isn't correct for Floats
  val mx = new MxMode
}

class MacUnit[T <: Data](inputType: T, weightType: T, cType: T, dType: T, meshFpProductPrecisionList: T, meshFpAccPrecisionList: T) (implicit ev: Arithmetic[T]) extends Module {
  import ev._
  val io = IO(new Bundle {
    val in_a  = Input(inputType)
    val in_b  = Input(weightType)
    val in_c  = Input(cType)
    val activation_mx_format = Input(UInt(2.W))
    val weight_mx_format = Input(UInt(2.W))
    val mx_fp8_altfmt = Input(Bool())
    val weight_mx_altfmt = Input(Bool())
    val act_lut_en = Input(Bool())     // per-operand runtime LUT-usage: activation
    val weight_lut_en = Input(Bool())  // per-operand runtime LUT-usage: weight
    val out_d = Output(dType)
  })

  io.out_d := io.in_c.mac_mx(io.in_a, io.in_b, meshFpProductPrecisionList, meshFpAccPrecisionList, io.activation_mx_format, io.weight_mx_format, io.mx_fp8_altfmt, io.weight_mx_altfmt, io.act_lut_en, io.weight_lut_en)
}

// TODO update documentation
/**
  * A PE implementing a MAC operation. Configured as fully combinational when integrated into a Mesh.
  * @param width Data width of operands
  */
class PE[T <: Data](inputType: T, weightType: T, outputType: T, accType: T, df: Dataflow.Value, max_simultaneous_matmuls: Int, meshFpProductPrecision: T, meshFpAccPrecision: T,
                    wide_prop: Boolean = false)
                   (implicit ev: Arithmetic[T]) extends Module { // Debugging variables
  import ev._

  val io = IO(new Bundle {
    val in_a = Input(inputType)
    val in_b = Input(outputType)
    val in_d = Input(if (wide_prop) outputType else weightType)   // non-MX: outputType
    val out_a = Output(inputType)
    val out_b = Output(outputType)
    val out_c = Output(outputType)

    val in_control = Input(new PEControl(accType))
    val out_control = Output(new PEControl(accType))

    val in_id = Input(UInt(log2Up(max_simultaneous_matmuls).W))
    val out_id = Output(UInt(log2Up(max_simultaneous_matmuls).W))

    val in_last = Input(Bool())
    val out_last = Output(Bool())

    val in_valid = Input(Bool())
    val out_valid = Output(Bool())

    val bad_dataflow = Output(Bool())
  })

  val cType = if (df == Dataflow.WS) weightType else accType

  // When creating PEs that support multiple dataflows, the
  // elaboration/synthesis tools often fail to consolidate and de-duplicate
  // MAC units. To force mac circuitry to be re-used, we create a "mac_unit"
  // module here which just performs a single MAC operation
  val mac_unit = Module(new MacUnit(inputType, weightType,
    if (df == Dataflow.WS) outputType else accType, outputType, meshFpProductPrecision, meshFpAccPrecision))

  val a  = io.in_a
  val b  = io.in_b
  val d  = io.in_d
  val c1 = Reg(cType)
  val c2 = Reg(cType)
  val dataflow = io.in_control.dataflow
  val prop  = io.in_control.propagate
  val shift = io.in_control.shift
  val id = io.in_id
  val last = io.in_last
  val valid = io.in_valid


  io.out_a := a
  io.out_control.dataflow := dataflow
  io.out_control.propagate := prop
  io.out_control.shift := shift
  io.out_control.mx := io.in_control.mx
  io.out_id := id
  io.out_last := last
  io.out_valid := valid


  mac_unit.io.in_a := a
  // the mode of the tile passing through this PE (from its control), not a live global
  mac_unit.io.activation_mx_format := io.in_control.mx.act_fmt
  mac_unit.io.weight_mx_format :=  io.in_control.mx.wgt_fmt
  mac_unit.io.mx_fp8_altfmt := io.in_control.mx.act_alt
  mac_unit.io.weight_mx_altfmt := io.in_control.mx.wgt_alt
  mac_unit.io.act_lut_en := io.in_control.mx.act_quad
  mac_unit.io.weight_lut_en := io.in_control.mx.wgt_quad

  val last_s = RegEnable(prop, valid)
  val flip = last_s =/= prop
  val shift_offset = Mux(flip, shift, 0.U)

  // Which dataflow are we using?
  val OUTPUT_STATIONARY = Dataflow.OS.id.U(1.W)
  val WEIGHT_STATIONARY = Dataflow.WS.id.U(1.W)

  // Is c1 being computed on, or propagated forward (in the output-stationary dataflow)?
  val COMPUTE = 0.U(1.W)
  val PROPAGATE = 1.U(1.W)

  io.bad_dataflow := false.B
  when ((df == Dataflow.OS).B || ((df == Dataflow.BOTH).B && dataflow === OUTPUT_STATIONARY)) {
    when(prop === PROPAGATE) {
      io.out_c := (c1 >> shift_offset).clippedToWidthOf(outputType)
      io.out_b := b
      mac_unit.io.in_b := b.asTypeOf(weightType)
      mac_unit.io.in_c := c2
      c2 := mac_unit.io.out_d
      c1 := d.withWidthOf(cType)
    }.otherwise {
      io.out_c := (c2 >> shift_offset).clippedToWidthOf(outputType)
      io.out_b := b
      mac_unit.io.in_b := b.asTypeOf(weightType)
      mac_unit.io.in_c := c1
      c1 := mac_unit.io.out_d
      c2 := d.withWidthOf(cType)
    }
  }.elsewhen ((df == Dataflow.WS).B || ((df == Dataflow.BOTH).B && dataflow === WEIGHT_STATIONARY)) {
    when(prop === PROPAGATE) {
      io.out_c := c1
      mac_unit.io.in_b := c2.asTypeOf(weightType)
      mac_unit.io.in_c := b
      io.out_b := mac_unit.io.out_d
      c1 := d
    }.otherwise {
      io.out_c := c2
      mac_unit.io.in_b := c1.asTypeOf(weightType)
      mac_unit.io.in_c := b
      io.out_b := mac_unit.io.out_d
      c2 := d
    }
  }.otherwise {
    io.bad_dataflow := true.B
    //assert(false.B, "unknown dataflow")
    io.out_c := DontCare
    io.out_b := DontCare
    mac_unit.io.in_b := b.asTypeOf(weightType)
    mac_unit.io.in_c := c2
  }

  when (!valid) {
    c1 := c1
    c2 := c2
    mac_unit.io.in_b := DontCare
    mac_unit.io.in_c := DontCare
  }
}