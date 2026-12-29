package mpcore.cfg

/// Parameterized MIPS32r6 / MIPS64r6 core configuration.
sealed trait CoreTier
object CoreTier {
  case object Tiny   extends CoreTier
  case object Little extends CoreTier
  case object Medium extends CoreTier
  case object Big    extends CoreTier
  case object Huge   extends CoreTier
}

final case class MpTransform(applyFn: MpConfig => MpConfig) {
  def apply(c: MpConfig): MpConfig = applyFn(c)
  def ++(next: MpTransform): MpTransform = MpTransform(c => next.applyFn(applyFn(c)))
}

case class MpConfig(
  tier: CoreTier = CoreTier.Big,
  targetMhz: Int = 150,
  pipeCuts: Boolean = true,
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
  cop2Slots: Int = 3,
  oooRobEntries: Int = 16,
  vlen: Int = 128,
  matrixTile: Int = 4,
  extHypervisor: Boolean = true
) {
  require(xlen == 32 || xlen == 64, s"Invalid xlen=$xlen")
  require(issueWidth >= 1 && issueWidth <= 4, s"Invalid issueWidth=$issueWidth")
  require(l1dWays >= mshrs && (l1dWays & (l1dWays - 1)) == 0, "l1dWays must be pow2 >= mshrs")
  require(cop2Slots >= 0 && cop2Slots <= 3, "cop2Slots out of range")
  require(targetMhz >= 50 && targetMhz <= 3400, s"targetMhz=$targetMhz out of range")
  require(!(tier == CoreTier.Tiny && issueWidth > 1), "Tiny tier must be single-issue")
  require(oooRobEntries >= 8 && (oooRobEntries & (oooRobEntries - 1)) == 0, s"oooRobEntries must be pow2 >= 8")
  require(vlen == 128 || vlen == 256 || vlen == 512, s"Invalid vlen=$vlen")
  require(matrixTile == 2 || matrixTile == 4, s"Invalid matrixTile=$matrixTile")
  require(!(targetMhz > 200 && !pipeCuts), s"targetMhz=$targetMhz requires pipeCuts=true")
}

object MpConfig {
  def WithTier(t: CoreTier): MpTransform = MpTransform { c =>
    t match {
      case CoreTier.Tiny   => mips32r6.copy(tier = CoreTier.Tiny, issueWidth = 1, l1dWays = 2, mshrs = 1)
      case CoreTier.Little => mips32r6.copy(targetMhz = c.targetMhz, pipeCuts = c.targetMhz > 200 || c.pipeCuts)
      case CoreTier.Medium => mips64r6.copy(tier = CoreTier.Medium, issueWidth = 2, l1dWays = 2, mshrs = 2, targetMhz = c.targetMhz)
      case CoreTier.Big    => mips64r6.copy(targetMhz = c.targetMhz, pipeCuts = true)
      case CoreTier.Huge   => mips64r6.copy(tier = CoreTier.Huge, issueWidth = 2, l1dWays = 8, mshrs = 4, targetMhz = math.max(c.targetMhz, 500), pipeCuts = true)
    }
  }
  def WithTargetMhz(mhz: Int): MpTransform = MpTransform { c =>
    c.copy(targetMhz = mhz, pipeCuts = c.pipeCuts || mhz > 200)
  }
  def mips32r6: MpConfig = MpConfig(tier = CoreTier.Little, targetMhz = 100, pipeCuts = false, xlen = 32, issueWidth = 1, extMsa = false)
  def mips64r6: MpConfig = MpConfig(tier = CoreTier.Big, targetMhz = 150, pipeCuts = true, xlen = 64, issueWidth = 2)
}
