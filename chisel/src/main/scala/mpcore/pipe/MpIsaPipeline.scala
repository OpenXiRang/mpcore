package mpcore.pipe

import chisel3._
import _root_.circt.stage.ChiselStage
import java.nio.file.{Files, Paths}

/// MIPS64r6 pipeline with kernel/user mode, SYSCALL/ERET, 4-entry JTLB, fault trap, and timer IRQ.
class MpIsaPipeline extends Module {
  val io = IO(new Bundle {
    val resetVec    = Input(UInt(64.W))
    val runEn       = Input(Bool())
    val imemAddr    = Output(UInt(64.W))
    val imemRdata   = Input(UInt(32.W))
    val dmemValid   = Output(Bool())
    val dmemWrite   = Output(Bool())
    val dmemAddr    = Output(UInt(64.W))
    val dmemWdata   = Output(UInt(64.W))
    val dmemRdata   = Input(UInt(64.W))
    val halted      = Output(Bool())
    val commitValid = Output(Bool())
    val commitPc    = Output(UInt(64.W))
    val commitRd    = Output(UInt(5.W))
    val commitWdata = Output(UInt(64.W))
    val timerIrq    = Input(Bool())
    val trapVecIn   = Input(UInt(64.W))
    val mmuEn       = Input(Bool())
    val tlbWrValid  = Input(Bool())
    val tlbWrIdx    = Input(UInt(2.W))
    val tlbWrVpn    = Input(UInt(52.W))
    val tlbWrPpn    = Input(UInt(52.W))
    val tlbWrRo     = Input(Bool())
    val privLevel   = Output(UInt(2.W))
    val trapValid   = Output(Bool())
    val trapCause   = Output(UInt(8.W))
    val epcOut      = Output(UInt(64.W))
  })
  val pc = RegInit(0x80000000L.U(64.W))
  val booted = RegInit(false.B)
  val halted = RegInit(false.B)
  val g = RegInit(VecInit(Seq.fill(32)(0.U(64.W))))
  val umMode = RegInit(1.U(2.W))     // 0=kernel, 1=user
  val epc = RegInit(0.U(64.W))
  val cause = RegInit(0.U(8.W))
  val savedUm = RegInit(1.U(2.W))
  val inHandler = RegInit(false.B)

  val tlbV = RegInit(VecInit(Seq.fill(4)(false.B)))
  val tlbVpn = RegInit(VecInit(Seq.fill(4)(0.U(52.W))))
  val tlbPpn = RegInit(VecInit(Seq.fill(4)(0.U(52.W))))
  val tlbRo = RegInit(VecInit(Seq.fill(4)(false.B)))
  when(io.tlbWrValid) {
    tlbV(io.tlbWrIdx) := true.B
    tlbVpn(io.tlbWrIdx) := io.tlbWrVpn
    tlbPpn(io.tlbWrIdx) := io.tlbWrPpn
    tlbRo(io.tlbWrIdx) := io.tlbWrRo
  }

  val insn = io.imemRdata
  val op = insn(31, 26); val rs = insn(25, 21); val rt = insn(20, 16); val rd = insn(15, 11); val fn = insn(5, 0)
  val rv = (i: UInt) => Mux(i === 0.U, 0.U(64.W), g(i))
  val rsV = rv(rs); val rtV = rv(rt)
  val si16 = chisel3.util.Cat(Mux(insn(15), chisel3.util.Fill(48, 1.U(1.W)), 0.U(48.W)), insn(15, 0))
  val ui16 = chisel3.util.Cat(0.U(48.W), insn(15, 0))

  val active = io.runEn && booted && !halted
  when(!booted && io.runEn) { pc := io.resetVec; booted := true.B }

  val nextPc = WireDefault(pc + 4.U)
  val wbEn = WireDefault(false.B); val wbRd = WireDefault(0.U(5.W)); val wbD = WireDefault(0.U(64.W))
  val dVal = WireDefault(false.B); val dWr = WireDefault(false.B)
  val dAddr = WireDefault(0.U(64.W)); val dWdat = WireDefault(0.U(64.W))
  val doHalt = WireDefault(false.B)
  val isSyscall = WireDefault(false.B)
  val isEret = WireDefault(false.B)

  // Preserve SYSCALL as halt when trapVecIn == 0 for legacy QEMU lockstep test; trap otherwise.
  when(op === 0.U && fn === "h0c".U) {
    when(io.trapVecIn === 0.U) { doHalt := true.B }.otherwise { isSyscall := true.B }
  }.elsewhen(insn === "h42000018".U) { isEret := true.B }                                           // ERET
  .elsewhen(op === 0.U && fn === "h0d".U) { doHalt := true.B }                                      // BREAK
  .elsewhen(op === "h09".U || op === "h19".U) { wbEn := true.B; wbRd := rt; wbD := rsV + si16 }    // ADDIU/DADDIU
  .elsewhen(op === "h0d".U) { wbEn := true.B; wbRd := rt; wbD := rsV | ui16 }                      // ORI
  .elsewhen(op === "h0c".U) { wbEn := true.B; wbRd := rt; wbD := rsV & ui16 }                      // ANDI
  .elsewhen(op === "h0f".U) {                                                                      // LUI
    wbEn := true.B; wbRd := rt
    wbD := chisel3.util.Cat(Mux(insn(15), chisel3.util.Fill(32, 1.U(1.W)), 0.U(32.W)), insn(15, 0), 0.U(16.W))
  }.elsewhen(op === 0.U && (fn === "h21".U || fn === "h2d".U)) { wbEn := true.B; wbRd := rd; wbD := rsV + rtV } // ADDU/DADDU
  .elsewhen(op === 0.U && (fn === "h23".U || fn === "h2f".U)) { wbEn := true.B; wbRd := rd; wbD := rsV - rtV }  // SUBU/DSUBU
  .elsewhen(op === 0.U && fn === "h24".U) { wbEn := true.B; wbRd := rd; wbD := rsV & rtV }         // AND
  .elsewhen(op === 0.U && fn === "h25".U) { wbEn := true.B; wbRd := rd; wbD := rsV | rtV }         // OR
  .elsewhen(op === 0.U && fn === "h26".U) { wbEn := true.B; wbRd := rd; wbD := rsV ^ rtV }         // XOR
  .elsewhen(op === 0.U && fn === "h35".U) { wbEn := true.B; wbRd := rd; wbD := Mux(rtV === 0.U, rsV, 0.U) } // SELEQZ
  .elsewhen(op === 0.U && fn === "h37".U) { wbEn := true.B; wbRd := rd; wbD := Mux(rtV =/= 0.U, rsV, 0.U) } // SELNEZ
  .elsewhen(op === "h3f".U) { dVal := active; dWr := true.B; dAddr := rsV + si16; dWdat := rtV }   // SD
  .elsewhen(op === "h37".U) { dVal := active; dAddr := rsV + si16; wbEn := true.B; wbRd := rt; wbD := io.dmemRdata } // LD
  .elsewhen(op === "h32".U) {                                                                      // BC (compact branch, no delay slot)
    val off = chisel3.util.Cat(Mux(insn(25), chisel3.util.Fill(36, 1.U(1.W)), 0.U(36.W)), insn(25, 0), 0.U(2.W))
    nextPc := pc + off
  }

  val hits = (0 until 4).map(i => tlbV(i) && tlbVpn(i) === dAddr(63, 12))
  val tlbHit = hits.reduce(_ || _)
  val tlbPpnHit = chisel3.util.Mux1H(hits, tlbPpn)
  val tlbRoHit = chisel3.util.Mux1H(hits, tlbRo)
  val physAddr = Mux(io.mmuEn, chisel3.util.Cat(tlbPpnHit, dAddr(11, 0)), dAddr)
  val pfUnmapped = io.mmuEn && dVal && !tlbHit
  val pfRo = io.mmuEn && dVal && tlbHit && dWr && tlbRoHit
  val takeIrq = active && !doHalt && !isEret && io.timerIrq && !inHandler && (io.trapVecIn =/= 0.U)
  val takeTrap = active && !doHalt && (takeIrq || isSyscall || pfUnmapped || pfRo) && (io.trapVecIn =/= 0.U)
  val causeW = Mux(takeIrq, 7.U(8.W), Mux(pfUnmapped, 2.U(8.W), Mux(pfRo, 3.U(8.W), 1.U(8.W))))

  when(active) {
    when(doHalt) { halted := true.B }
    .elsewhen(takeTrap) {
      epc := Mux(isSyscall, pc + 4.U, pc)
      cause := causeW
      savedUm := umMode
      umMode := 0.U
      inHandler := true.B
      pc := io.trapVecIn
    }.elsewhen(isEret) {
      umMode := savedUm
      inHandler := false.B
      pc := epc
    }.otherwise { pc := nextPc; when(wbEn && wbRd =/= 0.U) { g(wbRd) := wbD } }
  }
  io.imemAddr := pc
  io.dmemValid := dVal && !pfUnmapped && !pfRo
  io.dmemWrite := dWr && !pfUnmapped && !pfRo
  io.dmemAddr := physAddr
  io.dmemWdata := dWdat
  io.halted := halted
  io.commitValid := active && !doHalt && !takeTrap
  io.commitPc := pc
  io.commitRd := Mux(wbEn && !takeTrap, wbRd, 0.U)
  io.commitWdata := Mux(wbEn && wbRd =/= 0.U && !takeTrap, wbD, 0.U)
  io.privLevel := umMode
  io.trapValid := takeTrap
  io.trapCause := Mux(takeTrap, causeW, cause)
  io.epcOut := epc
}

object GenMpIsaPipeline extends App {
  val outDir = if (args.nonEmpty) args(0) else "../rtl"
  Files.createDirectories(Paths.get(outDir))
  val sv = ChiselStage.emitSystemVerilog(
    new MpIsaPipeline,
    firtoolOpts = Array("-disable-all-randomization", "-strip-debug-info", "--lowering-options=disallowLocalVariables,disallowPackedArrays", "-disable-layers=Verification")
  )
  val clean = "/* verilator lint_off DECLFILENAME */\n/* verilator lint_off UNUSEDSIGNAL */\n" +
    sv.linesIterator.filterNot(_.contains("layers-")).mkString("\n") +
    "\n/* verilator lint_on UNUSEDSIGNAL */\n/* verilator lint_on DECLFILENAME */\n"
  Files.writeString(Paths.get(outDir, "MpIsaPipeline.sv"), clean)
}
