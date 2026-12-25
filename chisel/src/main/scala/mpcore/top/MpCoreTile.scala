package mpcore.top

import chisel3._
import _root_.circt.stage.ChiselStage
import java.nio.file.{Files, Paths}
import mpcore.cfg.MpConfig
import mpcore.bus.CoreSocketIO
import mpcore.cache.CohL1Cache
import mpcore.mmu.MpPtw
import mpcore.pipe.MpTilePipe

/// Modular MIPS64r6 coherent tile combining 5-stage MpTilePipe + CohL1Cache + MpPtw + CoreSocketIO.
class MpCoreTile(val cfg: MpConfig = MpConfig.mips64r6) extends Module {
  val io = IO(new Bundle {
    val resetVec    = Input(UInt(64.W))
    val runEn       = Input(Bool())
    val socket      = new CoreSocketIO
    val halted      = Output(Bool())
    val pcOut       = Output(UInt(64.W))
    val commitCount = Output(UInt(64.W))
    val dualCount   = Output(UInt(64.W))
    val trapCount   = Output(UInt(32.W))
    val ptwWalks    = Output(UInt(32.W))
    val v0Out       = Output(UInt(64.W))
  })

  val pipe = Module(new MpTilePipe(cfg))
  val l1   = Module(new CohL1Cache(cfg))
  val ptw  = Module(new MpPtw(8))

  pipe.io.resetVec        := io.resetVec
  pipe.io.runEn           := io.runEn
  pipe.io.extIrq          := io.socket.extIrq
  pipe.io.probeInvalPulse := l1.io.probeInvalPulse
  pipe.io.probeInvalAddr  := l1.io.probeInvalAddr

  val dNeedsPtw = pipe.io.memValid
  ptw.io.mmuEn    := pipe.io.mmuEn
  ptw.io.pwBase   := pipe.io.pwBase
  ptw.io.tlbi     := pipe.io.tlbi
  ptw.io.reqValid := dNeedsPtw || pipe.io.ifValid
  ptw.io.reqWrite := dNeedsPtw && pipe.io.memWrite
  ptw.io.reqVa    := Mux(dNeedsPtw, pipe.io.memVa, pipe.io.ifVa)

  l1.io.ptwReqValid := ptw.io.ptwValid
  l1.io.ptwReqAddr  := ptw.io.ptwAddr
  ptw.io.ptwHit     := l1.io.ptwHit
  ptw.io.ptwRdata   := l1.io.ptwRdata
  l1.io.iflush      := pipe.io.tlbi

  val dPa     = ptw.io.respPa
  val dIsMmio = dPa < 0x40000000L.U(64.W)

  val dXlatOk = dNeedsPtw && ptw.io.respHit && !ptw.io.respFault
  l1.io.dReqValid := dXlatOk && !dIsMmio
  l1.io.dReqWrite := pipe.io.memWrite
  l1.io.dReqAddr  := dPa
  l1.io.dReqWdata := pipe.io.memWdata
  l1.io.dReqWstrb := pipe.io.memWstrb

  val mmioIssued = RegInit(false.B)
  val mmioReqGo  = dXlatOk && dIsMmio && !mmioIssued
  when(mmioReqGo && io.socket.mmio.ready) { mmioIssued := true.B }
  when(io.socket.mmio.rspValid) { mmioIssued := false.B }
  io.socket.mmio.valid := mmioReqGo
  io.socket.mmio.write := pipe.io.memWrite
  io.socket.mmio.addr  := dPa
  io.socket.mmio.wdata := pipe.io.memWdata
  io.socket.mmio.wstrb := pipe.io.memWstrb

  pipe.io.memReady := dXlatOk && Mux(dIsMmio, io.socket.mmio.rspValid, l1.io.dHit)
  pipe.io.memRdata := Mux(dIsMmio, io.socket.mmio.rdata, l1.io.dRdata)
  pipe.io.memFault := dNeedsPtw && ptw.io.respFault
  pipe.io.memCode  := ptw.io.respCode

  val iXlatOk = !dNeedsPtw && pipe.io.ifValid && ptw.io.respHit && !ptw.io.respFault
  val iPa     = ptw.io.respPa
  l1.io.ifReqValid := iXlatOk
  l1.io.ifReqAddr  := iPa
  pipe.io.ifReady  := iXlatOk && l1.io.ifHit
  pipe.io.ifInsn   := Mux(iPa(2), l1.io.ifRdata(63, 32), l1.io.ifRdata(31, 0))
  pipe.io.ifInsn2  := l1.io.ifRdata(63, 32)

  io.socket.coh <> l1.io.coh

  io.halted      := pipe.io.halted
  io.pcOut       := pipe.io.pcOut
  io.commitCount := pipe.io.commitCount
  io.dualCount   := pipe.io.dualCount
  io.trapCount   := pipe.io.trapCount
  io.ptwWalks    := ptw.io.walkCount
  io.v0Out       := pipe.io.v0Out
}

object GenMpCoreTile extends App {
  val outDir = if (args.nonEmpty) args(0) else "../rtl"
  Files.createDirectories(Paths.get(outDir))
  val sv = ChiselStage.emitSystemVerilog(
    new MpCoreTile(MpConfig.mips64r6),
    firtoolOpts = Array(
      "-disable-all-randomization",
      "-strip-debug-info",
      "--lowering-options=disallowLocalVariables,disallowPackedArrays",
      "-disable-layers=Verification"
    )
  )
  val clean = "/* verilator lint_off DECLFILENAME */\n/* verilator lint_off UNUSEDSIGNAL */\n" +
    sv.linesIterator.filterNot(_.contains("layers-")).mkString("\n") +
    "\n/* verilator lint_on UNUSEDSIGNAL */\n/* verilator lint_on DECLFILENAME */\n"
  Files.writeString(Paths.get(outDir, "MpCoreTile.sv"), clean)
}
