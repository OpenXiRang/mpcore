package mpcore

import org.scalatest.funsuite.AnyFunSuite
import _root_.circt.stage.ChiselStage
import mpcore.cfg.{CoreTier, MpConfig}
import mpcore.top.{MpCoreChisel, MpCoreTile}

class MpConfigSpec extends AnyFunSuite {
  test("presets and composed tiers elaborate cleanly") {
    assert(ChiselStage.emitSystemVerilog(new MpCoreChisel(MpConfig.mips32r6)).contains("module MpCoreChisel"))
    assert(ChiselStage.emitSystemVerilog(new MpCoreChisel(MpConfig.mips64r6)).contains("module MpCoreChisel"))
    val huge = (MpConfig.WithTier(CoreTier.Huge) ++ MpConfig.WithTargetMhz(1000))(MpConfig())
    assert(huge.tier == CoreTier.Huge && huge.l1dWays == 8 && huge.mshrs == 4 && huge.pipeCuts)
    assert(ChiselStage.emitSystemVerilog(new MpCoreChisel(huge)).contains("module MpCoreChisel"))
    assert(ChiselStage.emitSystemVerilog(new MpCoreTile(MpConfig.mips64r6)).contains("module MpCoreTile"))
    assert(ChiselStage.emitSystemVerilog(new MpCoreTile(huge)).contains("module MpCoreTile"))
  }
  test("dual-barrier rejects illegal tier and frequency combinations") {
    assertThrows[IllegalArgumentException] { MpConfig(l1dWays = 3, mshrs = 2) }
    assertThrows[IllegalArgumentException] { MpConfig(tier = CoreTier.Tiny, issueWidth = 2) }
    assertThrows[IllegalArgumentException] { MpConfig(targetMhz = 400, pipeCuts = false) }
  }
}
