package mpcore.top

import chisel3._
import _root_.circt.stage.ChiselStage
import java.nio.file.{Files, Paths}
import mpcore.cfg.MpConfig
import mpcore.exu.MpExu
import mpcore.mmu.MpCp0Jtlb

class MpCoreChisel(val cfg: MpConfig = MpConfig.mips64r6) extends Module {
  val io = IO(new Bundle {
    val start      = Input(Bool())
    val op         = Input(UInt(4.W))
    val a          = Input(UInt(cfg.xlen.W))
    val b          = Input(UInt(cfg.xlen.W))
    val ctMode     = Input(Bool())
    val fetchPc    = Input(UInt(cfg.xlen.W))
    val isExec     = Input(Bool())
    val busPending = Input(Bool())
    val busRsp     = Input(Bool())
    val busy       = Output(Bool())
    val done       = Output(Bool())
    val result     = Output(UInt(cfg.xlen.W))
    val xiFault    = Output(Bool())
    val busTimeout = Output(Bool())
    val cop2Hit    = Output(UInt(3.W))
    val cp0Count   = Output(UInt(32.W))
  })
  val exu = Module(new MpExu(cfg))
  val mmu = Module(new MpCp0Jtlb(cfg))
  exu.io.start := io.start; exu.io.op := io.op; exu.io.a := io.a; exu.io.b := io.b; exu.io.ctMode := io.ctMode
  mmu.io.reqVaddr := io.fetchPc; mmu.io.isExec := io.isExec
  mmu.io.tlbWrValid := false.B; mmu.io.tlbWrIdx := 0.U; mmu.io.tlbWrVpn := 0.U; mmu.io.tlbWrPfn := 0.U; mmu.io.tlbWrXi := false.B

  val wd = RegInit(0.U(16.W))
  val wdErr = RegInit(false.B)
  when(io.busPending && !io.busRsp) {
    when(wd >= cfg.busTimeoutCycles.U) { wdErr := true.B; wd := 0.U }
    .otherwise { wd := wd + 1.U }
  }.otherwise { wd := 0.U; when(io.busRsp) { wdErr := false.B } }

  io.busy := exu.io.busy; io.done := exu.io.done; io.result := exu.io.result
  io.xiFault := mmu.io.xiFault; io.busTimeout := wdErr; io.cop2Hit := exu.io.cop2Hit
  io.cp0Count := mmu.io.cp0Count
}

object GenMpCore extends App {
  val outDir = if (args.nonEmpty) args(0) else "../rtl"
  Files.createDirectories(Paths.get(outDir))
  val sv = ChiselStage.emitSystemVerilog(
    new MpCoreChisel(MpConfig.mips64r6),
    firtoolOpts = Array("-disable-all-randomization", "-strip-debug-info", "--lowering-options=disallowLocalVariables,disallowPackedArrays", "-disable-layers=Verification")
  )
  val clean = "/* verilator lint_off DECLFILENAME */\n/* verilator lint_off UNUSEDSIGNAL */\n" +
    sv.linesIterator.filterNot(_.contains("layers-")).mkString("\n") +
    "\n/* verilator lint_on UNUSEDSIGNAL */\n/* verilator lint_on DECLFILENAME */\n"
  Files.writeString(Paths.get(outDir, "MpCoreChisel.sv"), clean)
}
