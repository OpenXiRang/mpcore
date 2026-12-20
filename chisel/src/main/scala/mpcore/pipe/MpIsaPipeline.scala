package mpcore.pipe

import chisel3._
import _root_.circt.stage.ChiselStage
import java.nio.file.{Files, Paths}

/// MIPS64r6 instruction-executing pipeline with commit trace.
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
  })
  val pc = RegInit(0x80000000L.U(64.W))
  val booted = RegInit(false.B)
  val halted = RegInit(false.B)
  val g = RegInit(VecInit(Seq.fill(32)(0.U(64.W))))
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

  when(op === 0.U && fn === "h0c".U) { doHalt := true.B }                                          // SYSCALL
  .elsewhen(op === "h09".U || op === "h19".U) { wbEn := true.B; wbRd := rt; wbD := rsV + si16 }    // ADDIU / DADDIU
  .elsewhen(op === "h0d".U) { wbEn := true.B; wbRd := rt; wbD := rsV | ui16 }                      // ORI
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

  when(active) {
    when(doHalt) { halted := true.B }
    .otherwise { pc := nextPc; when(wbEn && wbRd =/= 0.U) { g(wbRd) := wbD } }
  }
  io.imemAddr := pc; io.dmemValid := dVal; io.dmemWrite := dWr; io.dmemAddr := dAddr; io.dmemWdata := dWdat
  io.halted := halted; io.commitValid := active && !doHalt; io.commitPc := pc
  io.commitRd := Mux(wbEn, wbRd, 0.U); io.commitWdata := Mux(wbEn && wbRd =/= 0.U, wbD, 0.U)
}

object GenMpIsaPipeline extends App {
  val outDir = if (args.nonEmpty) args(0) else "../rtl"
  Files.createDirectories(Paths.get(outDir))
  val sv = ChiselStage.emitSystemVerilog(
    new MpIsaPipeline,
    firtoolOpts = Array("-disable-all-randomization", "-strip-debug-info", "--lowering-options=disallowLocalVariables,disallowPackedArrays", "-disable-layers=Verification")
  )
  val clean = sv.linesIterator.filterNot(_.contains("layers-")).mkString("\n") + "\n"
  Files.writeString(Paths.get(outDir, "MpIsaPipeline.sv"), clean)
}
