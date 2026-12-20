package mpcore.cfg

/// Parameterized MIPS32r6 / MIPS64r6 core configuration.
case class MpConfig(
  xlen: Int = 64,
  issueWidth: Int = 2,
  l1dWays: Int = 4,
  mshrs: Int = 2,
  busTimeoutCycles: Int = 64,
  extCompactBr: Boolean = true,
  extDelaySlot: Boolean = false,
  extFp: Boolean = true,
  extMsa: Boolean = true,
  extDsp: Boolean = true,
  extConstTime: Boolean = true,
  cop2Slots: Int = 3
) {
  require(xlen == 32 || xlen == 64, s"Invalid xlen=$xlen")
  require(issueWidth == 1 || issueWidth == 2, s"Invalid issueWidth=$issueWidth")
  require(l1dWays >= mshrs && (l1dWays & (l1dWays - 1)) == 0, "l1dWays must be pow2 >= mshrs")
  require(cop2Slots >= 0 && cop2Slots <= 3, "cop2Slots out of range")
}

object MpConfig {
  def mips32r6: MpConfig = MpConfig(xlen = 32, issueWidth = 1, extMsa = false)
  def mips64r6: MpConfig = MpConfig(xlen = 64, issueWidth = 2)
}
