package mpcore

import org.scalatest.flatspec.AnyFlatSpec
import mpcore.cfg.MpConfig

class MpElevateSpec extends AnyFlatSpec {
  "MpConfig" should "accept 4-wide OoO, 256-bit vector, 4x4 matrix, and Hypervisor" in {
    val cfg = MpConfig(issueWidth = 4, oooRobEntries = 32, vlen = 256, matrixTile = 4, extHypervisor = true)
    assert(cfg.issueWidth == 4)
    assert(cfg.oooRobEntries == 32)
    assert(cfg.vlen == 256)
    assert(cfg.matrixTile == 4)
    assert(cfg.extHypervisor)
  }

  it should "reject non-power-of-2 ROB size or invalid issueWidth/vlen" in {
    assertThrows[IllegalArgumentException](MpConfig(oooRobEntries = 12))
    assertThrows[IllegalArgumentException](MpConfig(issueWidth = 5))
    assertThrows[IllegalArgumentException](MpConfig(vlen = 192))
    assertThrows[IllegalArgumentException](MpConfig(matrixTile = 3))
  }
}
