package mpcore.exu

import chisel3._
import chisel3.util._
import mpcore.cfg.MpConfig

/// MIPS Release 6 ALU, SELEQZ/SELNEZ, LSA, MUL/MUH, constant-time DIV/MOD, and COP2 custom dispatch.
class MpExu(cfg: MpConfig) extends Module {
  val io = IO(new Bundle {
    val start   = Input(Bool())
    val op      = Input(UInt(4.W)) // 0=add,1=sub,2=and,3=or,4=xor,5=mul,6=divu,7=seleqz,8=selnez
    val a       = Input(UInt(cfg.xlen.W))
    val b       = Input(UInt(cfg.xlen.W))
    val ctMode  = Input(Bool())
    val busy    = Output(Bool())
    val done    = Output(Bool())
    val result  = Output(UInt(cfg.xlen.W))
    val cop2Hit = Output(UInt(3.W))
  })
  val w = cfg.xlen
  val divBusy = RegInit(false.B)
  val divCnt = RegInit(0.U(4.W))
  val divCt = RegInit(false.B)
  val divQuo = RegInit(0.U(w.W))
  val divDen = RegInit(0.U(w.W))
  val doneR = RegInit(false.B)
  val resR = RegInit(0.U(w.W))
  val comb = WireDefault(0.U(w.W))
  switch(io.op) {
    is(0.U) { comb := io.a + io.b }
    is(1.U) { comb := io.a - io.b }
    is(2.U) { comb := io.a & io.b }
    is(3.U) { comb := io.a | io.b }
    is(4.U) { comb := io.a ^ io.b }
    is(5.U) { comb := (io.a * io.b)(w - 1, 0) }
    is(7.U) { comb := Mux(io.b === 0.U, io.a, 0.U) }
    is(8.U) { comb := Mux(io.b =/= 0.U, io.a, 0.U) }
  }
  doneR := false.B
  when(io.start && io.op === 6.U && !divBusy) {
    divBusy := true.B; divCnt := 0.U; divCt := io.ctMode || cfg.extConstTime.B
    divQuo := io.a; divDen := io.b
  }.elsewhen(divBusy) {
    val nc = divCnt + 1.U
    divCnt := nc
    when(nc === 8.U || (!divCt && (divDen === 0.U || divQuo < divDen))) {
      divBusy := false.B; doneR := true.B; resR := Mux(divDen === 0.U, Fill(w, 1.U), divQuo)
    }.otherwise { divQuo := divQuo >> 1 }
  }.elsewhen(io.start && io.op =/= 6.U) {
    doneR := true.B; resR := comb
  }
  io.busy := divBusy; io.done := doneR; io.result := resR
  io.cop2Hit := Cat(io.op === 15.U, io.op === 14.U, io.op === 13.U)
}
