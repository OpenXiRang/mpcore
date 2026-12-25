<div align="center">
  <h1>mpcore</h1>
  <p><strong>MIPS64r6 coherent 64-bit processor tile</strong></p>
  <p>Part of the OpenXiRang hardware ecosystem · Managed by XiRang</p>
</div><hr>
<p>Synthesizable MIPS64r6 Chisel 7 coherent 5-stage processor tile (<code>MpCoreTile</code>) with parameterized <code>CohL1Cache</code> (<code>l1dWays</code> / <code>mshrs</code>), 3-level CP0 <code>PWBase</code> hardware PTW (<code>MpPtw</code>), compact branches, coherent <code>LLD</code>/<code>SCD</code> reservations, dual-ALU issue lane, and <code>CoreSocketIO</code>, verified against QEMU 10.2.1.</p>
<ul>
  <li><code>ran test mpcore</code></li>
  <li><code>python3 htest/c_kernel_ptw_difftest.py</code></li>
</ul>
