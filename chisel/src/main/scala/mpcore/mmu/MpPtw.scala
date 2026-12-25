package mpcore.mmu

import chisel3._
import chisel3.util._

/// Architectural MIPS64r6 CP0 PWBase 4KB 3-level hardware Page-Table Walker + 8-entry JTLB.
/// Enforces MIPS EntryLo V (bit 1) valid and D (bit 2) dirty/writable bits, raising TLB-Mod (ExcCode=1) on RO store.
class MpPtw(val tlbEntries: Int = 8) extends Module {
  val io = IO(new Bundle {
    val mmuEn     = Input(Bool())       // CP0 Status.KX (bit 7)
    val pwBase    = Input(UInt(64.W))   // CP0 PWBase (rd=5, sel=5) root PA
    val tlbi      = Input(Bool())       // TLBWI / flush
    val reqValid  = Input(Bool())
    val reqWrite  = Input(Bool())
    val reqVa     = Input(UInt(64.W))
    val respHit   = Output(Bool())
    val respPa    = Output(UInt(64.W))
    val respFault = Output(Bool())
    val respCode  = Output(UInt(5.W))   // 1=TLB-Mod, 2=TLBL, 3=TLBS
    val ptwValid  = Output(Bool())
    val ptwAddr   = Output(UInt(64.W))
    val ptwHit    = Input(Bool())
    val ptwRdata  = Input(UInt(64.W))
    val walkCount = Output(UInt(32.W))
  })

  val tlbV   = RegInit(VecInit(Seq.fill(tlbEntries)(false.B)))
  val tlbVpn = RegInit(VecInit(Seq.fill(tlbEntries)(0.U(36.W))))
  val tlbPpn = RegInit(VecInit(Seq.fill(tlbEntries)(0.U(36.W))))
  val tlbRo  = RegInit(VecInit(Seq.fill(tlbEntries)(false.B)))
  val repl   = RegInit(0.U(log2Ceil(tlbEntries).W))
  val walks  = RegInit(0.U(32.W))

  val sIdle :: sWalk :: sFault :: Nil = Enum(3)
  val st        = RegInit(sIdle)
  val lvl       = RegInit(1.U(2.W))
  val walkAdr   = RegInit(0.U(64.W))
  val walkVpn   = RegInit(0.U(36.W))
  val faultCode = RegInit(0.U(5.W))

  val vpn    = io.reqVa(47, 12)
  val hits   = (0 until tlbEntries).map(i => tlbV(i) && tlbVpn(i) === vpn)
  val hitAny = hits.reduce(_ || _)
  val hitPpn = Mux1H(hits, tlbPpn)
  val hitRo  = Mux1H(hits, tlbRo)
  val permFail = io.mmuEn && io.reqValid && hitAny && io.reqWrite && hitRo

  when(io.tlbi) {
    for (i <- 0 until tlbEntries) { tlbV(i) := false.B }
    st := sIdle
  }.otherwise {
    switch(st) {
      is(sIdle) {
        when(io.mmuEn && io.reqValid && !hitAny) {
          walkVpn := io.reqVa(47, 12)
          lvl     := 1.U
          walkAdr := Cat(0.U(16.W), io.pwBase(47, 12), 0.U(12.W)) + Cat(0.U(52.W), io.reqVa(38, 30), 0.U(3.W))
          st      := sWalk
        }
      }
      is(sWalk) {
        when(io.ptwHit) {
          walks := walks + 1.U
          val desc = io.ptwRdata
          val vBit = desc(1) // MIPS EntryLo Valid = bit 1
          val dBit = desc(2) // MIPS EntryLo Dirty/Writable = bit 2
          val hBit = desc(6) // Huge page indicator at L1/L2
          when(lvl === 3.U) {
            when(vBit) {
              tlbV(repl)   := true.B
              tlbVpn(repl) := walkVpn
              tlbPpn(repl) := desc(47, 12)
              tlbRo(repl)  := !dBit
              repl := repl + 1.U
              st   := sIdle
            }.otherwise {
              faultCode := Mux(io.reqWrite, 3.U, 2.U) // TLBS / TLBL
              st := sFault
            }
          }.elsewhen(hBit && vBit) {
            val ppnHuge = Mux(lvl === 1.U,
              Cat(desc(47, 30), walkVpn(17, 0)),
              Cat(desc(47, 21), walkVpn(8, 0))
            )
            tlbV(repl)   := true.B
            tlbVpn(repl) := walkVpn
            tlbPpn(repl) := ppnHuge
            tlbRo(repl)  := !dBit
            repl := repl + 1.U
            st   := sIdle
          }.elsewhen(desc(47, 12) =/= 0.U) {
            val nextIdx = Mux(lvl === 1.U, walkVpn(17, 9), walkVpn(8, 0))
            lvl     := lvl + 1.U
            walkAdr := Cat(0.U(16.W), desc(47, 12), 0.U(12.W)) + Cat(0.U(52.W), nextIdx, 0.U(3.W))
          }.otherwise {
            faultCode := Mux(io.reqWrite, 3.U, 2.U)
            st := sFault
          }
        }
      }
      is(sFault) {
        st := sIdle
      }
    }
  }

  io.respHit   := !io.mmuEn || (hitAny && !permFail && st === sIdle)
  io.respPa    := Mux(io.mmuEn, Cat(0.U(16.W), hitPpn, io.reqVa(11, 0)), io.reqVa)
  io.respFault := permFail || (st === sFault)
  io.respCode  := Mux(permFail, 1.U(5.W), faultCode) // 1 = TLB-Mod
  io.ptwValid  := (st === sWalk)
  io.ptwAddr   := walkAdr
  io.walkCount := walks
}
