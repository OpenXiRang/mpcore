package mpcore.mmu

import chisel3._
import mpcore.cfg.MpConfig

/// CP0 register file + 16-entry JTLB with RI/XI W^X protection.
class MpCp0Jtlb(cfg: MpConfig) extends Module {
  val io = IO(new Bundle {
    val reqVaddr   = Input(UInt(cfg.xlen.W))
    val isExec     = Input(Bool())
    val tlbWrValid = Input(Bool())
    val tlbWrIdx   = Input(UInt(4.W))
    val tlbWrVpn   = Input(UInt((cfg.xlen - 13).W))
    val tlbWrPfn   = Input(UInt(cfg.xlen.W))
    val tlbWrXi    = Input(Bool())
    val paddr      = Output(UInt(cfg.xlen.W))
    val xiFault    = Output(Bool())
    val cp0Count   = Output(UInt(32.W))
  })
  val vpns = RegInit(VecInit(Seq.fill(16)(0.U((cfg.xlen - 13).W))))
  val pfns = RegInit(VecInit(Seq.fill(16)(0.U(cfg.xlen.W))))
  val xis  = RegInit(VecInit(Seq.fill(16)(false.B)))
  val vlds = RegInit(VecInit(Seq.fill(16)(false.B)))
  when(io.tlbWrValid) {
    vpns(io.tlbWrIdx) := io.tlbWrVpn; pfns(io.tlbWrIdx) := io.tlbWrPfn
    xis(io.tlbWrIdx) := io.tlbWrXi; vlds(io.tlbWrIdx) := true.B
  }
  val hits = (0 until 16).map(i => vlds(i) && vpns(i) === io.reqVaddr(cfg.xlen - 1, 13))
  val hitAny = hits.reduce(_ || _)
  io.paddr := Mux(hitAny, chisel3.util.Cat(chisel3.util.Mux1H(hits, pfns)(cfg.xlen - 1, 12), io.reqVaddr(11, 0)), io.reqVaddr)
  io.xiFault := hitAny && io.isExec && chisel3.util.Mux1H(hits, xis)
  val cnt = RegInit(0.U(32.W)); cnt := cnt + 1.U
  io.cp0Count := cnt
}
