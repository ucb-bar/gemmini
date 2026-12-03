package gemmini

import chisel3._
import chisel3.util._

// One read response on its way to the scratchpad: the response's XactTracker entry (lg_len_req from the beat) and its
// single data beat.
class LineGatherBeat[U <: Data](entryT: XactTrackerEntry[U], beatBits: Int) extends Bundle {
  val entry = entryT.cloneType
  val data = UInt(beatBits.W)
}

// A whole shared-memory line: 4 scratchpad rows starting at `row` (4-aligned), one 64 B Put. Each line write also
// reports one response's bytes (64) as read for `cmd_id`.
class LineGatherWrite(rowAddrBits: Int, lineBits: Int, cmdBits: Int) extends Bundle {
  val row = UInt(rowAddrBits.W)
  val data = UInt(lineBits.W)
  val cmd_id = UInt(cmdBits.W)
}

/** Load DMA line gather (GemminiArrayConfig.dma_line_gather).
  *
  * A 64 B read response for DRAM row k of an mvin holds 4 column blocks of 16 B, written to scratchpad rows
  * a + j * block_stride (j = 0..3, a = the response's first row). A shared-memory line is the 4 rows 4m .. 4m+3, so the
  * responses with a = 4m, 4m+1, 4m+2, 4m+3 (same stride, a multiple of 4, same command) together fill the 4 lines
  * 4m + j * block_stride: line j's row p is block j of the response with a = 4m + p. This unit holds such responses in
  * `nSlots` slots keyed by (a / 4, stride, command) and writes each full slot as 4 line writes, one per cycle.
  *
  * Everything else goes to `fb` (the normal BeatMerger path, one row per cycle): responses that do not fit the pattern,
  * responses that find no slot, and the responses of a slot still incomplete `timeout` cycles after it opened (evicted
  * one per cycle, before any new response is passed through). An evicted slot stays as a data-less bypass record so the
  * line's late rows also go to `fb`, instead of opening a slot that can never fill and waiting out another timeout.
  *
  * Completion: a slot's 4 line writes each report 64 B, so the last report of a slot comes with its last write and a
  * command's byte count can only reach its total once all of its rows are written.
  */
class LineGather[U <: Data](entryT: XactTrackerEntry[U], beatBits: Int, rowBits: Int, nSlots: Int, timeout: Int) extends Module {
  val rowsPerLine = 4
  require(beatBits == rowsPerLine * rowBits, s"LineGather: a beat ($beatBits b) must be 4 scratchpad rows ($rowBits b)")
  val beatBytes = beatBits / 8
  val addrBits = entryT.addr.getWidth
  val cmdBits = entryT.cmd_id.getWidth

  val io = IO(new Bundle {
    val in = Flipped(Decoupled(new LineGatherBeat(entryT, beatBits)))
    val fb = Decoupled(new LineGatherBeat(entryT, beatBits))
    val out = Decoupled(new LineGatherWrite(addrBits, beatBits, cmdBits))
    val busy = Output(Bool()) // responses held in slots
  })

  class Slot extends Bundle {
    val tmpl = entryT.cloneType // entry of the response that opened the slot
    val seen = UInt(rowsPerLine.W) // which of rows 4m .. 4m+3 have arrived
    val held = UInt(rowsPerLine.W) // which of them are held here (the rest went to fb)
    val bypass = Bool() // no data: the line went to fb in part, so its remaining rows go to fb as well
    val age = UInt(log2Up(timeout + 1).W)
  }
  val valid = RegInit(VecInit(Seq.fill(nSlots)(false.B)))
  val slots = Reg(Vec(nSlots, new Slot))
  val complete = VecInit(slots.map(sl => !sl.bypass && sl.held.andR))
  // slot data: one synchronous memory per row position p (a slot's response for row 4m + p), one read address for all
  // four; a read's data arrives the next cycle and goes into a small queue in front of `out` or `fb`
  // 3 entries: one being dequeued, one written this cycle, one read in flight, so reads can issue every cycle
  val qDepth = 3
  val mem = Seq.fill(rowsPerLine)(SyncReadMem(nSlots, UInt(beatBits.W)))
  val outQ = Module(new Queue(new LineGatherWrite(addrBits, beatBits, cmdBits), qDepth))
  val evQ = Module(new Queue(new LineGatherBeat(entryT, beatBits), qDepth))

  val evicting = RegInit(false.B)
  val eslot = Reg(UInt(log2Up(nSlots).W))
  val draining = RegInit(false.B)
  val dslot = Reg(UInt(log2Up(nSlots).W))
  val j = RegInit(0.U(2.W))

  // ---- incoming response
  val e = io.in.bits.entry
  val elig = !e.is_acc && !e.has_acc_bitwidth && e.shift === 0.U && e.spad_row_offset === 0.U &&
    e.bytes_to_read === beatBytes.U && e.lg_len_req === log2Ceil(beatBytes).U && e.repeats === 0.U &&
    e.pixel_repeats === 1.U && // one copy, no shift: the PixelRepeater would pass the rows through unchanged
    e.block_stride(1, 0) === 0.U
  val key = e.addr >> 2
  val pos = e.addr(1, 0)
  val hits = VecInit((0 until nSlots).map { i =>
    valid(i) && (slots(i).tmpl.addr >> 2) === key && slots(i).tmpl.block_stride === e.block_stride &&
      slots(i).tmpl.cmd_id === e.cmd_id && !slots(i).seen(pos)
  })
  val hasHit = hits.asUInt.orR
  val hitIdx = PriorityEncoder(hits)
  // a row of a line that is being evicted or already went to fb in part: it goes to fb too (after the eviction)
  val hitBypass = slots(hitIdx).bypass || (evicting && eslot === hitIdx)
  // new slot: a free one, else reclaim a bypass record (worst case its later rows open a slot that times out)
  val free = valid.map(!_)
  val reclaim = (0 until nSlots).map(i => valid(i) && slots(i).bypass)
  val hasAlloc = free.reduce(_ || _) || reclaim.reduce(_ || _)
  val allocIdx = Mux(free.reduce(_ || _), PriorityEncoder(free), PriorityEncoder(reclaim))
  val takeable = elig && Mux(hasHit, !hitBypass, hasAlloc)

  // ---- fallback output: an evicted slot's responses first, else the incoming response if it is not taken
  val ev = slots(eslot)
  val epos = PriorityEncoder(ev.held)
  val evEntry = WireInit(ev.tmpl)
  evEntry.addr := Cat(ev.tmpl.addr >> 2, epos)
  val pass = io.in.valid && !takeable && !evicting && !evQ.io.deq.valid
  io.fb.valid := evQ.io.deq.valid || pass
  io.fb.bits := Mux(evQ.io.deq.valid, evQ.io.deq.bits, io.in.bits)
  evQ.io.deq.ready := io.fb.ready
  io.in.ready := takeable || (!evicting && !evQ.io.deq.valid && io.fb.ready)

  // ---- memory reads: eviction first, else drain; issued only when the read's queue has room for its data
  val rdV = RegInit(false.B)
  val rdEv = Reg(Bool())
  val evIssue = evicting && (evQ.io.count +& (rdV && rdEv)) < qDepth.U
  val dCand = VecInit((0 until nSlots).map(i => valid(i) && complete(i) && !(evicting && eslot === i.U)))
  val cur = Mux(draining, dslot, PriorityEncoder(dCand))
  val dIssue = !evIssue && (draining || dCand.asUInt.orR) && (outQ.io.count +& (rdV && !rdEv)) < qDepth.U
  val rdata = VecInit(mem.map(_.read(Mux(evIssue, eslot, cur), evIssue || dIssue)))
  val s = slots(cur)
  val rdJ = RegNext(j)
  val rdPos = RegNext(epos)
  val rdEntry = RegNext(evEntry)
  val rdRow = RegNext(Cat(s.tmpl.addr >> 2, 0.U(2.W)) + j * s.tmpl.block_stride)
  val rdCmd = RegNext(s.tmpl.cmd_id)
  rdV := evIssue || dIssue
  rdEv := evIssue
  outQ.io.enq.valid := rdV && !rdEv
  outQ.io.enq.bits.row := rdRow
  outQ.io.enq.bits.data := Cat((rowsPerLine - 1 to 0 by -1).map(p => (rdata(p) >> (rdJ * rowBits.U))(rowBits - 1, 0)))
  outQ.io.enq.bits.cmd_id := rdCmd
  evQ.io.enq.valid := rdV && rdEv
  evQ.io.enq.bits.entry := rdEntry
  evQ.io.enq.bits.data := rdata(rdPos)
  io.out <> outQ.io.deq
  io.busy := (valid zip slots).map { case (v, sl) => v && !sl.bypass }.reduce(_ || _) || rdV ||
    outQ.io.deq.valid || evQ.io.deq.valid

  // ---- ages (before the slot writes below, which reset the age of a newly opened slot)
  for (i <- 0 until nSlots) {
    when (valid(i) && !complete(i) && slots(i).age =/= timeout.U) { slots(i).age := slots(i).age + 1.U }
    // a bypass record whose rows never all arrived: drop it
    when (valid(i) && slots(i).bypass && slots(i).age === timeout.U) { valid(i) := false.B }
  }

  // ---- eviction of a slot that stayed incomplete for `timeout` cycles; it then becomes a bypass record
  val evCand = VecInit((0 until nSlots).map(i => valid(i) && !slots(i).bypass && !complete(i) && slots(i).age === timeout.U))
  when (!evicting && evCand.asUInt.orR) {
    evicting := true.B
    eslot := PriorityEncoder(evCand)
  }
  when (evIssue) {
    slots(eslot).held := ev.held & ~UIntToOH(epos, rowsPerLine)
    when (PopCount(ev.held) === 1.U) {
      evicting := false.B
      when (ev.seen.andR) { valid(eslot) := false.B }
        .otherwise { slots(eslot).bypass := true.B; slots(eslot).age := 0.U }
    }
  }

  // ---- a row of a bypass line passed to fb
  when (io.in.fire && !takeable && elig && hasHit) {
    slots(hitIdx).seen := slots(hitIdx).seen | UIntToOH(pos, rowsPerLine)
    when ((slots(hitIdx).seen | UIntToOH(pos, rowsPerLine)).andR) { valid(hitIdx) := false.B }
  }

  // ---- slot fill
  when (io.in.fire && takeable) {
    val idx = Mux(hasHit, hitIdx, allocIdx)
    when (hasHit) {
      slots(idx).seen := slots(idx).seen | UIntToOH(pos, rowsPerLine)
      slots(idx).held := slots(idx).held | UIntToOH(pos, rowsPerLine)
    }.otherwise {
      valid(idx) := true.B
      slots(idx).tmpl := e
      slots(idx).seen := UIntToOH(pos, rowsPerLine)
      slots(idx).held := UIntToOH(pos, rowsPerLine)
      slots(idx).bypass := false.B
      slots(idx).age := 0.U
    }
  }
  val fillIdx = Mux(hasHit, hitIdx, allocIdx)
  for (p <- 0 until rowsPerLine) {
    when (io.in.fire && takeable && pos === p.U) { mem(p).write(fillIdx, io.in.bits.data) }
  }

  // ---- drain: a full slot becomes 4 line writes (memory reads), back to back
  // not a slot being evicted: one that completed in the cycle its eviction started is evicted, not drained
  when (dIssue) {
    when (j === (rowsPerLine - 1).U) {
      j := 0.U
      draining := false.B
      valid(cur) := false.B
    }.otherwise {
      j := j + 1.U
      draining := true.B
      dslot := cur
    }
  }
}
