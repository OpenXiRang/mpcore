package mpcore.pipe

import chisel3._
import chisel3.util._
import mpcore.cfg.MpConfig

/// 5-stage pipelined MIPS64r6 execution core (IF -> ID -> EX/AGU -> MEM -> WB)
/// with compact branches (BC/BALC/BEQC/BNEC/BLTC/BGEC/BLTUC/BGEUC/BEQZC/BNEZC/JIC/JIALC),
/// classic delay-slot branch compatibility (BEQ/BNE/JR/JALR/JAL), BTB, EX/MEM/WB forwarding,
/// load-use interlock, 4-cycle R6 MulDiv, coherent LLD/SCD reservations, EX-evaluated dual-ALU lane,
/// and CP0 (PWBase, BadVAddr, Status, Cause, EPC, EBase).
class MpTilePipe(val cfg: MpConfig) extends Module {
  val io = IO(new Bundle {
    val resetVec        = Input(UInt(64.W))
    val runEn           = Input(Bool())
    val extIrq          = Input(Bool())
    val probeInvalPulse = Input(Bool())
    val probeInvalAddr  = Input(UInt(64.W))
    val ifValid         = Output(Bool())
    val ifVa            = Output(UInt(64.W))
    val ifReady         = Input(Bool())
    val ifInsn          = Input(UInt(32.W))
    val ifInsn2         = Input(UInt(32.W))
    val memValid        = Output(Bool())
    val memWrite        = Output(Bool())
    val memVa           = Output(UInt(64.W))
    val memWdata        = Output(UInt(64.W))
    val memWstrb        = Output(UInt(8.W))
    val memReady        = Input(Bool())
    val memRdata        = Input(UInt(64.W))
    val memFault        = Input(Bool())
    val memCode         = Input(UInt(5.W))
    val mmuEn           = Output(Bool())
    val pwBase          = Output(UInt(64.W))
    val tlbi            = Output(Bool())
    val halted          = Output(Bool())
    val pcOut           = Output(UInt(64.W))
    val commitCount     = Output(UInt(64.W))
    val dualCount       = Output(UInt(64.W))
    val trapCount       = Output(UInt(32.W))
    val v0Out           = Output(UInt(64.W))
  })

  val pc       = RegInit(0x40000000L.U(64.W))
  val booted   = RegInit(false.B)
  val halted   = RegInit(false.B)
  val g        = RegInit(VecInit(Seq.fill(32)(0.U(64.W))))
  val cp0PwBase = RegInit(0.U(64.W))
  val cp0BadVa  = RegInit(0.U(64.W))
  val cp0Status = RegInit(0.U(64.W)) // bit 0=IE, bit 1=EXL, bit 7=KX (paging enable)
  val cp0Cause  = RegInit(0.U(64.W))
  val cp0Epc    = RegInit(0.U(64.W))
  val cp0Ebase  = RegInit(0.U(64.W))
  val inTrap    = RegInit(false.B)

  // Coherent LLD/SCD reservation state
  val llValid = RegInit(false.B)
  val llAddr  = RegInit(0.U(64.W))

  val cmtCnt  = RegInit(0.U(64.W))
  val dualCnt = RegInit(0.U(64.W))
  val trapCnt = RegInit(0.U(32.W))

  // 8-entry BTB (for compact branches)
  val btbV   = RegInit(VecInit(Seq.fill(8)(false.B)))
  val btbTag = RegInit(VecInit(Seq.fill(8)(0.U(16.W))))
  val btbTgt = RegInit(VecInit(Seq.fill(8)(0.U(64.W))))
  val btbCtr = RegInit(VecInit(Seq.fill(8)(1.U(2.W))))

  val idValid  = RegInit(false.B)
  val idPc     = RegInit(0.U(64.W))
  val idInsn   = RegInit(0.U(32.W))
  val idPredTk = RegInit(false.B)
  val idPredTg = RegInit(0.U(64.W))
  val idDualV  = RegInit(false.B)
  val idInsn2  = RegInit(0.U(32.W))

  val exValid  = RegInit(false.B)
  val exPc     = RegInit(0.U(64.W))
  val exInsn   = RegInit(0.U(32.W))
  val exPredTk = RegInit(false.B)
  val exPredTg = RegInit(0.U(64.W))
  val exDualV  = RegInit(false.B)
  val exInsn2  = RegInit(0.U(32.W))

  val memValidR = RegInit(false.B)
  val memPcR    = RegInit(0.U(64.W))
  val memIsLd   = RegInit(false.B)
  val memIsSt   = RegInit(false.B)
  val memIsScd  = RegInit(false.B)
  val memSize   = RegInit(3.U(2.W))
  val memSign   = RegInit(false.B)
  val memAddrR  = RegInit(0.U(64.W))
  val memWdatR  = RegInit(0.U(64.W))
  val memWbEn   = RegInit(false.B)
  val memRdR    = RegInit(0.U(5.W))
  val memAluRes = RegInit(0.U(64.W))
  val memWb2En  = RegInit(false.B)
  val memRd2R   = RegInit(0.U(5.W))
  val memVal2R  = RegInit(0.U(64.W))
  val memDualR  = RegInit(false.B)
  val memHaltR  = RegInit(false.B)

  val wbValidR  = RegInit(false.B)
  val wbEnR     = RegInit(false.B)
  val wbRdR     = RegInit(0.U(5.W))
  val wbDataR   = RegInit(0.U(64.W))
  val wb2EnR    = RegInit(false.B)
  val wbRd2R    = RegInit(0.U(5.W))
  val wbData2R  = RegInit(0.U(64.W))
  val wbDualR   = RegInit(false.B)

  val mdBusy = RegInit(false.B)
  val mdCnt  = RegInit(0.U(3.W))
  val mdRes  = RegInit(0.U(64.W))

  when(!booted && io.runEn) {
    pc := io.resetVec
    booted := true.B
  }

  // Coherent invalidation probe clears LL reservation if matching line
  when(io.probeInvalPulse && llValid && (llAddr === io.probeInvalAddr)) {
    llValid := false.B
  }

  val active = io.runEn && booted && !halted
  val tlbiPulse = WireDefault(false.B)
  io.tlbi := tlbiPulse

  def sext(v: UInt, w: Int): UInt = Cat(Fill(64 - w, v(w - 1)), v(w - 1, 0))
  def sext32(v: UInt): UInt = sext(v(31, 0), 32)
  def zext32(v: UInt): UInt = Cat(0.U(32.W), v(31, 0))

  def readReg(idx: UInt): UInt = {
    val base = Mux(idx === 0.U, 0.U(64.W), g(idx))
    val fromWb = Mux(wbValidR && wbEnR && wbRdR === idx && idx =/= 0.U, wbDataR,
                 Mux(wbValidR && wb2EnR && wbRd2R === idx && idx =/= 0.U, wbData2R, base))
    val fromMem = Mux(memValidR && !memIsLd && memWbEn && memRdR === idx && idx =/= 0.U, memAluRes,
                  Mux(memValidR && memWb2En && memRd2R === idx && idx =/= 0.U, memVal2R, fromWb))
    fromMem
  }

  // ---- MEM stage handshake ----
  val memNeedBus  = memValidR && (memIsLd || memIsSt)
  val memByteOff  = memAddrR(2, 0)
  val memBaseStrb = MuxLookup(memSize, 0xFF.U(8.W))(Seq(0.U -> 0x01.U, 1.U -> 0x03.U, 2.U -> 0x0F.U, 3.U -> 0xFF.U))
  io.memValid := memNeedBus
  io.memWrite := memValidR && memIsSt
  io.memVa    := memAddrR
  io.memWdata := memWdatR << (memByteOff << 3)
  io.memWstrb := (memBaseStrb << memByteOff)(7, 0)

  val memFaultTake = memNeedBus && io.memFault
  val memStall     = memNeedBus && !io.memReady && !io.memFault

  val shiftedRd = io.memRdata >> (memByteOff << 3)
  val ldFinal = MuxLookup(memSize, shiftedRd)(Seq(
    0.U -> Mux(memSign, sext(shiftedRd(7, 0), 8), Cat(0.U(56.W), shiftedRd(7, 0))),
    1.U -> Mux(memSign, sext(shiftedRd(15, 0), 16), Cat(0.U(48.W), shiftedRd(15, 0))),
    2.U -> Mux(memSign, sext(shiftedRd(31, 0), 32), Cat(0.U(32.W), shiftedRd(31, 0))),
    3.U -> shiftedRd
  ))

  // ---- EX stage decode & execute ----
  val ins  = exInsn
  val op   = ins(31, 26)
  val rs   = ins(25, 21)
  val rt   = ins(20, 16)
  val rd   = ins(15, 11)
  val sa   = ins(10, 6)
  val fn   = ins(5, 0)
  val rsV  = readReg(rs)
  val rtV  = readReg(rt)
  val si16 = sext(ins(15, 0), 16)
  val ui16 = Cat(0.U(48.W), ins(15, 0))
  val si21 = sext(ins(20, 0), 21)
  val si26 = sext(ins(25, 0), 26)

  val exWbEn     = WireDefault(false.B)
  val exWbRd     = WireDefault(rd)
  val exWbVal    = WireDefault(0.U(64.W))
  val exIsLd     = WireDefault(false.B)
  val exIsSt     = WireDefault(false.B)
  val exIsLld    = WireDefault(false.B)
  val exIsScd    = WireDefault(false.B)
  val exMemSz    = WireDefault(3.U(2.W))
  val exMemSgn   = WireDefault(false.B)
  val exMemAdr   = WireDefault(0.U(64.W))
  val exMemWdat  = WireDefault(rtV)
  val exIsBr     = WireDefault(false.B)
  val exIsDsBr   = WireDefault(false.B) // classic MIPS delay-slot branch/jump
  val exBrTaken  = WireDefault(false.B)
  val exBrTgt    = WireDefault(exPc + 4.U)
  val exDoHalt   = WireDefault(false.B)
  val exIsSys    = WireDefault(false.B)
  val exIsEret   = WireDefault(false.B)
  val exIsMulDiv = WireDefault(false.B)
  val exMdVal    = WireDefault(0.U(64.W))
  val exSysFlush = WireDefault(false.B)

  def readCp0(rNum: UInt, sel: UInt): UInt = {
    val k = Cat(rNum, sel)
    MuxLookup(k, 0.U(64.W))(Seq(
      ((5 << 3) | 5).U(8.W)  -> cp0PwBase,
      ((8 << 3) | 0).U(8.W)  -> cp0BadVa,
      ((12 << 3) | 0).U(8.W) -> cp0Status,
      ((13 << 3) | 0).U(8.W) -> cp0Cause,
      ((14 << 3) | 0).U(8.W) -> cp0Epc,
      ((15 << 3) | 1).U(8.W) -> cp0Ebase
    ))
  }

  when(exValid) {
    // 1. CP0 (MFC0 / DMFC0 / MTC0 / DMTC0 / ERET / TLBWI / WAIT)
    when(op === 0x10.U) {
      val sel = ins(2, 0)
      when(ins === 0x42000018L.U) {
        exIsEret := true.B
      }.elsewhen(ins === 0x42000002L.U || ins === 0x42000006L.U) {
        tlbiPulse := !memStall && !mdBusy; exSysFlush := true.B
      }.elsewhen(rs === 0x00.U || rs === 0x01.U) {
        val cv = readCp0(rd, sel)
        exWbEn := true.B; exWbRd := rt; exWbVal := Mux(rs === 0x00.U, sext32(cv), cv)
      }.elsewhen(rs === 0x04.U || rs === 0x05.U) {
        when(!memStall && !mdBusy) {
          val k = Cat(rd, sel)
          switch(k) {
            is(((5 << 3) | 5).U(8.W))  { cp0PwBase := rtV; exSysFlush := true.B }
            is(((8 << 3) | 0).U(8.W))  { cp0BadVa  := rtV }
            is(((12 << 3) | 0).U(8.W)) { cp0Status := rtV; exSysFlush := true.B }
            is(((13 << 3) | 0).U(8.W)) { cp0Cause  := rtV }
            is(((14 << 3) | 0).U(8.W)) { cp0Epc    := rtV }
            is(((15 << 3) | 1).U(8.W)) { cp0Ebase  := rtV }
          }
        }
      }
    // 2. SPECIAL (op == 0x00)
    }.elsewhen(op === 0x00.U) {
      when(fn === 0x0D.U) {
        exDoHalt := true.B // BREAK
      }.elsewhen(fn === 0x0C.U) {
        exIsSys := true.B // SYSCALL
      }.elsewhen(fn === 0x0F.U) {
        // SYNC
      }.elsewhen(fn === 0x09.U || fn === 0x08.U) {
        // JALR / JR (1 delay slot)
        exIsDsBr := true.B; exBrTaken := true.B; exBrTgt := rsV
        when(fn === 0x09.U && rd =/= 0.U) { exWbEn := true.B; exWbRd := rd; exWbVal := exPc + 8.U }
      }.elsewhen(fn >= 0x18.U && fn <= 0x1F.U) {
        // MIPS64r6 Mul/Div/Mod (sa=2 -> lo/quot, sa=3 -> hi/rem)
        exIsMulDiv := true.B; exWbEn := true.B; exWbRd := rd
        val a32u = rsV(31, 0); val b32u = rtV(31, 0)
        val a32s = rsV(31, 0).asSInt; val b32s = rtV(31, 0).asSInt
        val p32s = (a32s * b32s).asUInt; val p32u = a32u * b32u
        val p64s = (rsV.asSInt * rtV.asSInt).asUInt; val p64u = rsV * rtV
        val q32s = Mux(b32u === 0.U, 0.U(32.W), (a32s / b32s).asUInt(31, 0))
        val r32s = Mux(b32u === 0.U, 0.U(32.W), (a32s % b32s).asUInt(31, 0))
        val q32u = Mux(b32u === 0.U, 0.U(32.W), (a32u / b32u)(31, 0))
        val r32u = Mux(b32u === 0.U, 0.U(32.W), (a32u % b32u)(31, 0))
        val q64s = Mux(rtV === 0.U, 0.U(64.W), (rsV.asSInt / rtV.asSInt).asUInt)
        val r64s = Mux(rtV === 0.U, 0.U(64.W), (rsV.asSInt % rtV.asSInt).asUInt)
        val q64u = Mux(rtV === 0.U, 0.U(64.W), rsV / rtV)
        val r64u = Mux(rtV === 0.U, 0.U(64.W), rsV % rtV)
        val isHi = (sa === 3.U)
        exMdVal := MuxLookup(fn, p64u(63, 0))(Seq(
          0x18.U -> sext32(Mux(isHi, p32s(63, 32), p32s(31, 0))),
          0x19.U -> sext32(Mux(isHi, p32u(63, 32), p32u(31, 0))),
          0x1A.U -> sext32(Mux(isHi, r32s, q32s)),
          0x1B.U -> sext32(Mux(isHi, r32u, q32u)),
          0x1C.U -> Mux(isHi, p64s(127, 64), p64s(63, 0)),
          0x1D.U -> Mux(isHi, p64u(127, 64), p64u(63, 0)),
          0x1E.U -> Mux(isHi, r64s, q64s),
          0x1F.U -> Mux(isHi, r64u, q64u)
        ))
        exWbVal := exMdVal
      }.otherwise {
        val sh5 = rsV(4, 0); val sh6 = rsV(5, 0)
        val sh32 = Cat(1.U(1.W), sa)
        exWbEn := (ins =/= 0.U)
        exWbRd := rd
        exWbVal := MuxLookup(fn, 0.U(64.W))(Seq(
          0x00.U -> sext32((rtV(31, 0) << sa)(31, 0)),
          0x02.U -> sext32(Mux(rs(0), (rtV(31, 0) >> sa) | (rtV(31, 0) << (32.U - sa))(31, 0), rtV(31, 0) >> sa)),
          0x03.U -> sext32((rtV(31, 0).asSInt >> sa).asUInt),
          0x04.U -> sext32((rtV(31, 0) << sh5)(31, 0)),
          0x06.U -> sext32(Mux(sa(0), (rtV(31, 0) >> sh5) | (rtV(31, 0) << (32.U - sh5))(31, 0), rtV(31, 0) >> sh5)),
          0x07.U -> sext32((rtV(31, 0).asSInt >> sh5).asUInt),
          0x14.U -> (rtV << sh6),
          0x16.U -> Mux(sa(0), (rtV >> sh6) | (rtV << (64.U - sh6)), rtV >> sh6),
          0x17.U -> (rtV.asSInt >> sh6).asUInt,
          0x20.U -> sext32(rsV(31, 0) + rtV(31, 0)),
          0x21.U -> sext32(rsV(31, 0) + rtV(31, 0)),
          0x22.U -> sext32(rsV(31, 0) - rtV(31, 0)),
          0x23.U -> sext32(rsV(31, 0) - rtV(31, 0)),
          0x24.U -> (rsV & rtV),
          0x25.U -> (rsV | rtV),
          0x26.U -> (rsV ^ rtV),
          0x27.U -> ~(rsV | rtV),
          0x2A.U -> Mux(rsV.asSInt < rtV.asSInt, 1.U, 0.U),
          0x2B.U -> Mux(rsV < rtV, 1.U, 0.U),
          0x2C.U -> (rsV + rtV),
          0x2D.U -> (rsV + rtV),
          0x2E.U -> (rsV - rtV),
          0x2F.U -> (rsV - rtV),
          0x35.U -> Mux(rtV === 0.U, rsV, 0.U), // SELEQZ
          0x37.U -> Mux(rtV =/= 0.U, rsV, 0.U), // SELNEZ
          0x38.U -> (rtV << sa),
          0x3A.U -> Mux(rs(0), (rtV >> sa) | (rtV << (64.U - sa)), rtV >> sa),
          0x3B.U -> (rtV.asSInt >> sa).asUInt,
          0x3C.U -> (rtV << sh32),
          0x3E.U -> Mux(rs(0), (rtV >> sh32) | (rtV << (64.U - sh32)), rtV >> sh32),
          0x3F.U -> (rtV.asSInt >> sh32).asUInt
        ))
      }
    // 3. REGIMM (op == 0x01: DAHI, DATI, BLTZ, BGEZ, BAL)
    }.elsewhen(op === 0x01.U) {
      when(rt === 0x06.U) {
        exWbEn := true.B; exWbRd := rs; exWbVal := rsV + (si16 << 32) // DAHI
      }.elsewhen(rt === 0x1E.U) {
        exWbEn := true.B; exWbRd := rs; exWbVal := rsV + (si16 << 48) // DATI
      }.elsewhen(rt === 0x00.U) {
        exIsDsBr := true.B; exBrTaken := rsV.asSInt < 0.S; exBrTgt := exPc + 4.U + (si16 << 2)
      }.elsewhen(rt === 0x01.U) {
        exIsDsBr := true.B; exBrTaken := rsV.asSInt >= 0.S; exBrTgt := exPc + 4.U + (si16 << 2)
      }.elsewhen(rt === 0x11.U) {
        exIsDsBr := true.B; exBrTaken := rsV.asSInt >= 0.S; exBrTgt := exPc + 4.U + (si16 << 2)
        exWbEn := true.B; exWbRd := 31.U; exWbVal := exPc + 8.U
      }
    // 4. Classic delay-slot J / JAL / BEQ / BNE
    }.elsewhen(op === 0x02.U || op === 0x03.U) {
      exIsDsBr := true.B; exBrTaken := true.B; exBrTgt := Cat(exPc(63, 28), ins(25, 0), 0.U(2.W))
      when(op === 0x03.U) { exWbEn := true.B; exWbRd := 31.U; exWbVal := exPc + 8.U }
    }.elsewhen(op === 0x04.U || op === 0x05.U) {
      exIsDsBr := true.B
      exBrTaken := Mux(op === 0x04.U, rsV === rtV, rsV =/= rtV)
      exBrTgt := exPc + 4.U + (si16 << 2)
    // 5. POP06 / POP07 (BLEZ/BGTZ delay-slot when rt==0, compact BGEUC/BLTUC/BLEZALC/BGEZALC/BGTZALC/BLTZALC when rt!=0)
    }.elsewhen(op === 0x06.U) {
      when(rt === 0.U) {
        exIsDsBr := true.B; exBrTaken := rsV.asSInt <= 0.S; exBrTgt := exPc + 4.U + (si16 << 2)
      }.elsewhen(rs === 0.U) {
        exIsBr := true.B; exBrTaken := rtV.asSInt <= 0.S; exBrTgt := exPc + 4.U + (si16 << 2)
        exWbEn := true.B; exWbRd := 31.U; exWbVal := exPc + 4.U
      }.elsewhen(rs === rt) {
        exIsBr := true.B; exBrTaken := rtV.asSInt >= 0.S; exBrTgt := exPc + 4.U + (si16 << 2)
        exWbEn := true.B; exWbRd := 31.U; exWbVal := exPc + 4.U
      }.otherwise {
        exIsBr := true.B; exBrTaken := rsV >= rtV; exBrTgt := exPc + 4.U + (si16 << 2) // BGEUC
      }
    }.elsewhen(op === 0x07.U) {
      when(rt === 0.U) {
        exIsDsBr := true.B; exBrTaken := rsV.asSInt > 0.S; exBrTgt := exPc + 4.U + (si16 << 2)
      }.elsewhen(rs === 0.U) {
        exIsBr := true.B; exBrTaken := rtV.asSInt > 0.S; exBrTgt := exPc + 4.U + (si16 << 2)
        exWbEn := true.B; exWbRd := 31.U; exWbVal := exPc + 4.U
      }.elsewhen(rs === rt) {
        exIsBr := true.B; exBrTaken := rtV.asSInt < 0.S; exBrTgt := exPc + 4.U + (si16 << 2)
        exWbEn := true.B; exWbRd := 31.U; exWbVal := exPc + 4.U
      }.otherwise {
        exIsBr := true.B; exBrTaken := rsV < rtV; exBrTgt := exPc + 4.U + (si16 << 2) // BLTUC
      }
    // 6. MIPS64r6 Compact branches: POP10(0x08 BEQC/BEQZALC), POP30(0x18 BNEC/BNEZALC), POP66(0x16), POP76(0x17), BC(0x32), BALC(0x3A), JIC/BEQZC(0x36), JIALC/BNEZC(0x3E)
    }.elsewhen(op === 0x08.U) {
      exIsBr := true.B; exBrTgt := exPc + 4.U + (si16 << 2)
      when(rs === 0.U && rt =/= 0.U) {
        exBrTaken := rtV === 0.U; exWbEn := true.B; exWbRd := 31.U; exWbVal := exPc + 4.U
      }.otherwise {
        exBrTaken := rsV === rtV // BEQC
      }
    }.elsewhen(op === 0x18.U) {
      exIsBr := true.B; exBrTgt := exPc + 4.U + (si16 << 2)
      when(rs === 0.U && rt =/= 0.U) {
        exBrTaken := rtV =/= 0.U; exWbEn := true.B; exWbRd := 31.U; exWbVal := exPc + 4.U
      }.otherwise {
        exBrTaken := rsV =/= rtV // BNEC
      }
    }.elsewhen(op === 0x16.U) {
      exIsBr := true.B; exBrTgt := exPc + 4.U + (si16 << 2)
      exBrTaken := Mux(rs === 0.U, rtV.asSInt <= 0.S, Mux(rs === rt, rtV.asSInt >= 0.S, rsV.asSInt >= rtV.asSInt))
    }.elsewhen(op === 0x17.U) {
      exIsBr := true.B; exBrTgt := exPc + 4.U + (si16 << 2)
      exBrTaken := Mux(rs === 0.U, rtV.asSInt > 0.S, Mux(rs === rt, rtV.asSInt < 0.S, rsV.asSInt < rtV.asSInt))
    }.elsewhen(op === 0x32.U || op === 0x3A.U) {
      exIsBr := true.B; exBrTaken := true.B; exBrTgt := exPc + 4.U + (si26 << 2) // BC / BALC
      when(op === 0x3A.U) { exWbEn := true.B; exWbRd := 31.U; exWbVal := exPc + 4.U }
    }.elsewhen(op === 0x36.U || op === 0x3E.U) {
      exIsBr := true.B
      when(rs === 0.U) {
        // JIC / JIALC
        exBrTaken := true.B; exBrTgt := rtV + si16
        when(op === 0x3E.U) { exWbEn := true.B; exWbRd := 31.U; exWbVal := exPc + 4.U }
      }.otherwise {
        // BEQZC / BNEZC
        exBrTaken := Mux(op === 0x36.U, rsV === 0.U, rsV =/= 0.U)
        exBrTgt := exPc + 4.U + (si21 << 2)
      }
    // 7. Immediate ALU & AUI/DAUI
    }.elsewhen(op === 0x09.U) {
      exWbEn := true.B; exWbRd := rt; exWbVal := sext32(rsV(31, 0) + si16(31, 0))
    }.elsewhen(op === 0x0A.U) {
      exWbEn := true.B; exWbRd := rt; exWbVal := Mux(rsV.asSInt < si16.asSInt, 1.U, 0.U)
    }.elsewhen(op === 0x0B.U) {
      exWbEn := true.B; exWbRd := rt; exWbVal := Mux(rsV < si16, 1.U, 0.U)
    }.elsewhen(op === 0x0C.U) {
      exWbEn := true.B; exWbRd := rt; exWbVal := rsV & ui16
    }.elsewhen(op === 0x0D.U) {
      exWbEn := true.B; exWbRd := rt; exWbVal := rsV | ui16
    }.elsewhen(op === 0x0E.U) {
      exWbEn := true.B; exWbRd := rt; exWbVal := rsV ^ ui16
    }.elsewhen(op === 0x0F.U) {
      exWbEn := true.B; exWbRd := rt; exWbVal := sext32(rsV(31, 0) + Cat(ins(15, 0), 0.U(16.W))) // LUI / AUI
    }.elsewhen(op === 0x19.U) {
      exWbEn := true.B; exWbRd := rt; exWbVal := rsV + si16 // DADDIU
    }.elsewhen(op === 0x1D.U) {
      exWbEn := true.B; exWbRd := rt; exWbVal := rsV + sext(Cat(ins(15, 0), 0.U(16.W)), 32) // DAUI
    // 8. PCREL (op == 0x3B: ADDIUPC, LDPC, AUIPC, ALUIPC)
    }.elsewhen(op === 0x3B.U) {
      when(ins(20, 19) === 0.U) {
        exWbEn := true.B; exWbRd := rs; exWbVal := exPc + (sext(ins(18, 0), 19) << 2) // ADDIUPC
      }.elsewhen(ins(20, 19) === 2.U) {
        exIsLd := true.B; exMemSz := 3.U; exMemAdr := Cat(exPc(63, 3), 0.U(3.W)) + (sext(ins(17, 0), 18) << 3)
        exWbEn := true.B; exWbRd := rs // LDPC
      }.elsewhen(ins(20, 16) === 0x1E.U) {
        exWbEn := true.B; exWbRd := rs; exWbVal := exPc + (si16 << 16) // AUIPC
      }.elsewhen(ins(20, 16) === 0x1F.U) {
        exWbEn := true.B; exWbRd := rs; exWbVal := Cat((exPc + (si16 << 16))(63, 16), 0.U(16.W)) // ALUIPC
      }
    // 9. SPECIAL3 (op == 0x1F: SEB, SEH, EXT/DEXT/INS/DINS, R6 LLD/SCD)
    }.elsewhen(op === 0x1F.U) {
      when(fn === 0x20.U) {
        exWbEn := true.B; exWbRd := rd
        exWbVal := Mux(sa === 0x10.U, sext(rtV(7, 0), 8), sext(rtV(15, 0), 16))
      }.elsewhen(fn === 0x37.U) {
        // R6 LLD rt, off9(rs)
        val ea = rsV + sext(ins(15, 7), 9)
        exIsLd := true.B; exIsLld := true.B; exMemSz := 3.U; exMemAdr := ea
        exWbEn := true.B; exWbRd := rt
      }.elsewhen(fn === 0x27.U) {
        // R6 SCD rt, off9(rs)
        val ea = rsV + sext(ins(15, 7), 9)
        val ok = llValid && (llAddr === Cat(ea(63, 3), 0.U(3.W)))
        exIsScd := true.B
        exIsSt  := ok; exMemSz := 3.U; exMemAdr := ea; exMemWdat := rtV
        exWbEn  := true.B; exWbRd := rt; exWbVal := Mux(ok, 1.U, 0.U)
      }.elsewhen(fn === 0x00.U || fn === 0x01.U || fn === 0x02.U || fn === 0x03.U) {
        // EXT / DEXTM / DEXTU / DEXT
        val pos = Mux(fn === 0x02.U, Cat(1.U(1.W), sa), Cat(0.U(1.W), sa))
        val szM1 = Mux(fn === 0x01.U, Cat(1.U(1.W), rd), Cat(0.U(1.W), rd))
        val len = szM1 +& 1.U
        val msk = Mux(len === 64.U, ~0.U(64.W), (1.U(65.W) << len)(63, 0) - 1.U)
        val res = (rsV >> pos) & msk
        exWbEn := true.B; exWbRd := rt; exWbVal := Mux(fn === 0x00.U, sext32(res), res)
      }.elsewhen(fn === 0x04.U || fn === 0x05.U || fn === 0x06.U || fn === 0x07.U) {
        // INS / DINSM / DINSU / DINS
        val pos = Mux(fn === 0x06.U, Cat(1.U(1.W), sa), Cat(0.U(1.W), sa))
        val msb = Mux(fn === 0x05.U || fn === 0x06.U, Cat(1.U(1.W), rd), Cat(0.U(1.W), rd))
        val len = msb - pos +& 1.U
        val msk = Mux(len === 64.U, ~0.U(64.W), (1.U(65.W) << len)(63, 0) - 1.U)
        val res = (rtV & ~(msk << pos)) | ((rsV & msk) << pos)
        exWbEn := true.B; exWbRd := rt; exWbVal := Mux(fn === 0x04.U, sext32(res), res)
      }
    // 10. Loads / Stores
    }.elsewhen(op === 0x20.U || op === 0x21.U || op === 0x23.U || op === 0x24.U ||
               op === 0x25.U || op === 0x27.U || op === 0x37.U) {
      exIsLd := true.B; exWbEn := true.B; exWbRd := rt; exMemAdr := rsV + si16
      exMemSz := Mux(op === 0x37.U, 3.U, Mux(op === 0x23.U || op === 0x27.U, 2.U, Mux(op === 0x21.U || op === 0x25.U, 1.U, 0.U)))
      exMemSgn := (op === 0x20.U || op === 0x21.U || op === 0x23.U)
    }.elsewhen(op === 0x28.U || op === 0x29.U || op === 0x2B.U || op === 0x3F.U) {
      exIsSt := true.B; exMemAdr := rsV + si16; exMemWdat := rtV
      exMemSz := Mux(op === 0x3F.U, 3.U, Mux(op === 0x2B.U, 2.U, Mux(op === 0x29.U, 1.U, 0.U)))
    }
  }

  // Multi-cycle MulDiv stall control
  val mdStart = exValid && exIsMulDiv && !mdBusy && !memStall && !memFaultTake
  val mdStall = exValid && exIsMulDiv && (!mdBusy || mdCnt =/= 3.U)
  when(mdStart) {
    mdBusy := true.B; mdCnt := 1.U; mdRes := exMdVal
  }.elsewhen(mdBusy) {
    when(mdCnt === 3.U) { mdBusy := false.B; mdCnt := 0.U }
    .otherwise { mdCnt := mdCnt + 1.U }
  }

  // Wait for delay slot instruction in ID when executing a classic MIPS delay-slot branch
  val dsWait = exValid && exIsDsBr && !idValid

  // Secondary dual-ALU lane evaluated in EX
  val dIsAddi = (exInsn2(31, 26) === 0x09.U) || (exInsn2(31, 26) === 0x19.U)
  val dIsW    = (exInsn2(31, 26) === 0x09.U) || (exInsn2(31, 26) === 0.U && exInsn2(5, 0) === 0x21.U)
  val exDualRd = Mux(dIsAddi, exInsn2(20, 16), exInsn2(15, 11))
  val dRsV     = readReg(exInsn2(25, 21))
  val dRtV     = readReg(exInsn2(20, 16))
  val dSi16    = sext(exInsn2(15, 0), 16)
  val dSum     = Mux(dIsAddi, dRsV + dSi16, dRsV + dRtV)
  val exDualRes = Mux(dIsW, sext32(dSum), dSum)

  // Trap / IRQ / Redirect
  val irqEnabled = cp0Status(0) && !cp0Status(1) && !inTrap && (cp0Ebase =/= 0.U)
  val takeIrq    = active && io.extIrq && irqEnabled && !memStall && !mdStall && !memFaultTake && !exValid && !memValidR
  val takeSys    = exValid && exIsSys && !memStall && !mdStall && !memFaultTake
  val takeEret   = exValid && exIsEret && !memStall && !mdStall && !memFaultTake
  val brMispred  = exValid && (exIsBr || exSysFlush) && !memStall && !mdStall && !memFaultTake &&
                   ((exBrTaken =/= exPredTk) || (exBrTaken && exBrTgt =/= exPredTg) || exSysFlush)
  val dsTaken    = exValid && exIsDsBr && exBrTaken && idValid && !memStall && !mdStall && !memFaultTake

  // Load-use interlock across both lanes
  val idRs = idInsn(25, 21); val idRt = idInsn(20, 16)
  val id2Rs = idInsn2(25, 21); val id2Rt = idInsn2(20, 16)
  val loadUseHazard = exValid && exIsLd && idValid &&
                      (exWbRd =/= 0.U) && (
                        exWbRd === idRs || exWbRd === idRt ||
                        (idDualV && (exWbRd === id2Rs || exWbRd === id2Rt))
                      )

  // Dual-issue eligibility (only pure ALU pairs, never delay-slot or branch!)
  val canDual = if (cfg.issueWidth >= 2) {
    val i1 = io.ifInsn; val i2 = io.ifInsn2
    val i1Op = i1(31, 26); val i1Fn = i1(5, 0)
    val i1IsImm = (i1Op === 0x09.U || i1Op === 0x19.U || i1Op === 0x0C.U || i1Op === 0x0D.U || i1Op === 0x0E.U) && (i1(20, 16) =/= 0.U)
    val i1IsReg = (i1Op === 0.U) && (i1Fn === 0x21.U || i1Fn === 0x23.U || i1Fn === 0x2D.U || i1Fn === 0x2F.U ||
                   i1Fn === 0x24.U || i1Fn === 0x25.U || i1Fn === 0x26.U) && (i1(15, 11) =/= 0.U)
    val i1Rd = Mux(i1IsImm, i1(20, 16), i1(15, 11))
    val i2IsAddi = (i2(31, 26) === 0x09.U || i2(31, 26) === 0x19.U) && (i2(20, 16) =/= 0.U)
    val i2IsAdd  = (i2(31, 26) === 0.U) && (i2(5, 0) === 0x21.U || i2(5, 0) === 0x2D.U) && (i2(15, 11) =/= 0.U)
    val i2Rd = Mux(i2IsAddi, i2(20, 16), i2(15, 11))
    val i2Rs = i2(25, 21); val i2Rt = i2(20, 16)
    val noDepI1 = (i2Rs =/= i1Rd) && (i2IsAddi || i2Rt =/= i1Rd) && (i2Rd =/= i1Rd)
    (pc(2) === 0.U) && (i1IsImm || i1IsReg) && (i2IsAddi || i2IsAdd) && noDepI1
  } else false.B

  when(wbValidR) {
    cmtCnt := cmtCnt + Mux(wbDualR, 2.U, 1.U)
    when(wbDualR) { dualCnt := dualCnt + 1.U }
    when(wbEnR && wbRdR =/= 0.U) { g(wbRdR) := wbDataR }
    when(wb2EnR && wbRd2R =/= 0.U) { g(wbRd2R) := wbData2R }
  }

  when(memFaultTake) {
    cp0Epc    := memPcR
    cp0BadVa  := memAddrR
    cp0Cause  := Cat(0.U(57.W), io.memCode, 0.U(2.W)) // ExcCode at bits [6:2]
    cp0Status := cp0Status | 2.U(64.W)                // EXL = 1
    llValid   := false.B
    inTrap    := true.B
    trapCnt   := trapCnt + 1.U
    pc        := cp0Ebase
    memValidR := false.B; exValid := false.B; idValid := false.B; wbValidR := false.B
  }.elsewhen(!memStall) {
    when(memValidR && memHaltR) {
      halted := true.B; wbValidR := false.B
    }.otherwise {
      wbValidR := memValidR
      wbEnR    := memWbEn
      wbRdR    := memRdR
      wbDataR  := Mux(memIsLd, ldFinal, memAluRes)
      wb2EnR   := memWb2En
      wbRd2R   := memRd2R
      wbData2R := memVal2R
      wbDualR  := memDualR
    }

    when(takeSys) {
      cp0Epc    := exPc + 4.U
      cp0Cause  := Cat(0.U(57.W), 8.U(5.W), 0.U(2.W)) // ExcCode=8 Syscall
      cp0Status := cp0Status | 2.U(64.W)
      llValid   := false.B
      inTrap    := true.B
      trapCnt   := trapCnt + 1.U
      pc        := cp0Ebase
      memValidR := false.B; exValid := false.B; idValid := false.B
    }.elsewhen(takeEret) {
      inTrap    := false.B
      cp0Status := cp0Status & ~2.U(64.W)
      llValid   := false.B
      pc        := cp0Epc
      memValidR := false.B; exValid := false.B; idValid := false.B
    }.elsewhen(takeIrq) {
      cp0Epc    := pc
      cp0Cause  := 0x00000400L.U(64.W) // IP2=1, ExcCode=0 Interrupt
      cp0Status := cp0Status | 2.U(64.W)
      llValid   := false.B
      inTrap    := true.B
      trapCnt   := trapCnt + 1.U
      pc        := cp0Ebase
      memValidR := false.B; exValid := false.B; idValid := false.B
    }.elsewhen(!mdStall && !dsWait) {
      when(exValid && exIsLld) {
        llValid := true.B
        llAddr  := Cat(exMemAdr(63, 3), 0.U(3.W))
      }.elsewhen(exValid && exIsScd) {
        llValid := false.B
      }

      memValidR := exValid
      memPcR    := exPc
      memIsLd   := exIsLd
      memIsSt   := exIsSt
      memIsScd  := exIsScd
      memSize   := exMemSz
      memSign   := exMemSgn
      memAddrR  := exMemAdr
      memWdatR  := exMemWdat
      memWbEn   := exWbEn
      memRdR    := exWbRd
      memAluRes := Mux(exIsMulDiv, mdRes, exWbVal)
      memWb2En  := exDualV
      memRd2R   := exDualRd
      memVal2R  := exDualRes
      memDualR  := exDualV
      memHaltR  := exDoHalt

      when(exValid && exIsBr) {
        val bi = exPc(4, 2)
        btbV(bi)   := true.B
        btbTag(bi) := exPc(20, 5)
        btbTgt(bi) := exBrTgt
        when(exBrTaken && btbCtr(bi) =/= 3.U) { btbCtr(bi) := btbCtr(bi) + 1.U }
        when(!exBrTaken && btbCtr(bi) =/= 0.U) { btbCtr(bi) := btbCtr(bi) - 1.U }
      }

      when(brMispred) {
        pc      := Mux(exSysFlush, exPc + 4.U, Mux(exBrTaken, exBrTgt, exPc + 4.U))
        exValid := false.B
        idValid := false.B
      }.elsewhen(dsTaken) {
        // Let delay-slot instruction in ID enter EX, kill IF, redirect PC to branch target!
        exValid  := idValid
        exPc     := idPc
        exInsn   := idInsn
        exPredTk := false.B
        exPredTg := idPc + 4.U
        exDualV  := false.B
        exInsn2  := 0.U
        idValid  := false.B
        pc       := exBrTgt
      }.elsewhen(loadUseHazard) {
        exValid := false.B
      }.otherwise {
        exValid  := idValid
        exPc     := idPc
        exInsn   := idInsn
        exPredTk := idPredTk
        exPredTg := idPredTg
        exDualV  := idDualV
        exInsn2  := idInsn2

        val bIdx = pc(4, 2)
        val bHit = btbV(bIdx) && btbTag(bIdx) === pc(20, 5)
        val pTk  = bHit && btbCtr(bIdx)(1)
        val pTg  = Mux(pTk, btbTgt(bIdx), pc + Mux(canDual, 8.U, 4.U))
        when(active && io.ifReady && !exDoHalt) {
          idValid  := true.B
          idPc     := pc
          idInsn   := io.ifInsn
          idPredTk := pTk
          idPredTg := pTg
          idDualV  := canDual && !pTk
          idInsn2  := io.ifInsn2
          pc       := pTg
        }.otherwise {
          idValid := false.B
        }
      }
    }.elsewhen(dsWait && !mdStall) {
      // Fetch the delay-slot instruction into ID while holding EX
      when(active && io.ifReady) {
        idValid  := true.B
        idPc     := pc
        idInsn   := io.ifInsn
        idPredTk := false.B
        idPredTg := pc + 4.U
        idDualV  := false.B
        idInsn2  := 0.U
        pc       := pc + 4.U
      }
    }
  }

  io.ifValid     := active && !loadUseHazard && !mdBusy
  io.ifVa        := pc
  io.mmuEn       := cp0Status(7) // Status.KX paging enable
  io.pwBase      := cp0PwBase
  io.halted      := halted
  io.pcOut       := pc
  io.commitCount := cmtCnt
  io.dualCount   := dualCnt
  io.trapCount   := trapCnt
  io.v0Out       := g(2)
}
