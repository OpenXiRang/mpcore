package mpcore

import org.scalatest.funsuite.AnyFunSuite
import _root_.circt.stage.ChiselStage
import mpcore.cfg.MpConfig
import mpcore.top.MpCoreChisel

class MpConfigSpec extends AnyFunSuite {
  test("MIPS32r6 and MIPS64r6 elaborate cleanly") {
    assert(ChiselStage.emitSystemVerilog(new MpCoreChisel(MpConfig.mips32r6)).contains("module MpCoreChisel"))
    assert(ChiselStage.emitSystemVerilog(new MpCoreChisel(MpConfig.mips64r6)).contains("module MpCoreChisel"))
  }
  test("dual-barrier rejects invalid l1dWays") {
    assertThrows[IllegalArgumentException] { MpConfig(l1dWays = 3, mshrs = 2) }
  }
}
