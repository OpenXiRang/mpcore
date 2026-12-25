#!/usr/bin/env python3
"""Differential test: Chisel MpIsaPipeline RTL vs qemu-system-mips64el 10.2.1 (I6400 MIPS64r6)."""
import os, re, socket, struct, subprocess, sys, tempfile, time
from pathlib import Path

ROOT = Path(__file__).resolve().parent.parent
RTL = ROOT / "rtl" / "MpIsaPipeline.sv"

def I(op, rs, rt, imm): return ((op & 0x3F) << 26) | ((rs & 0x1F) << 21) | ((rt & 0x1F) << 16) | (imm & 0xFFFF)
def R(rs, rt, rd, fn):  return ((rs & 0x1F) << 21) | ((rt & 0x1F) << 16) | ((rd & 0x1F) << 11) | (fn & 0x3F)

PROG = [
    I(0x19, 0, 2, 42),       # daddiu $2, $0, 42
    I(0x19, 0, 3, 17),       # daddiu $3, $0, 17
    R(2, 3, 4, 0x2d),        # daddu  $4, $2, $3  -> 59
    R(4, 3, 5, 0x2f),        # dsubu  $5, $4, $3  -> 42
    R(2, 3, 6, 0x24),        # and    $6, $2, $3
    R(2, 3, 7, 0x25),        # or     $7, $2, $3
    R(2, 3, 8, 0x26),        # xor    $8, $2, $3
    I(0x0d, 0, 9, 0x1234),   # ori    $9, $0, 0x1234
    R(2, 0, 10, 0x35),       # seleqz $10, $2, $0 -> 42
    R(2, 3, 11, 0x37),       # selnez $11, $2, $3 -> 42
    R(2, 3, 12, 0x35),       # seleqz $12, $2, $3 -> 0
    I(0x0f, 0, 13, 0x8001),  # lui    $13, 0x8001  -> 0xffffffff80010000
    I(0x3f, 13, 4, 0),       # sd     $4, 0($13)
    I(0x37, 13, 14, 0),      # ld     $14, 0($13)  -> 59
]
RTL_PROG = PROG + [0x0000000c]              # SYSCALL
QEMU_PROG = PROG + [0x1000ffff, 0x00000000] # b .; nop

TB = r'''
#include <cstdint>
#include <cstdio>
#include <cstring>
#include <fstream>
#include <vector>
#include "VMpIsaPipeline.h"
#include "verilated.h"
static constexpr uint64_t BASE = 0xffffffff80000000ULL;
static constexpr size_t SZ = 0x20000;
int main(int argc, char** argv) {
    Verilated::commandArgs(argc, argv);
    std::vector<uint8_t> mem(SZ, 0);
    std::ifstream f(argv[1], std::ios::binary);
    f.read(reinterpret_cast<char*>(mem.data()), SZ);
    auto r32 = [&](uint64_t a){ uint32_t v=0; if (a>=BASE && a-BASE+4<=SZ) std::memcpy(&v, mem.data()+(a-BASE), 4); return v; };
    auto r64 = [&](uint64_t a){ uint64_t v=0; if (a>=BASE && a-BASE+8<=SZ) std::memcpy(&v, mem.data()+(a-BASE), 8); return v; };
    auto w64 = [&](uint64_t a, uint64_t d){ if (a>=BASE && a-BASE+8<=SZ) std::memcpy(mem.data()+(a-BASE), &d, 8); };
    VMpIsaPipeline dut;
    dut.clock=0; dut.reset=1; dut.io_resetVec=BASE; dut.io_runEn=0; dut.io_imemRdata=0; dut.io_dmemRdata=0;
    dut.io_timerIrq=0; dut.io_trapVecIn=0; dut.io_mmuEn=0; dut.io_tlbWrValid=0; dut.io_tlbWrIdx=0; dut.io_tlbWrVpn=0; dut.io_tlbWrPpn=0; dut.io_tlbWrRo=0;
    for(int i=0;i<4;i++){ dut.clock=0; dut.eval(); dut.clock=1; dut.eval(); }
    dut.reset=0; dut.io_runEn=1;
    uint64_t regs[32]={0};
    for(int c=0;c<100;c++){
        dut.clock=0; dut.eval();
        dut.io_imemRdata = r32(dut.io_imemAddr); dut.eval();
        if (dut.io_dmemValid) dut.io_dmemRdata = r64(dut.io_dmemAddr);
        dut.eval();
        if (dut.io_commitValid && dut.io_commitRd > 0) regs[dut.io_commitRd] = dut.io_commitWdata;
        if (dut.io_dmemValid && dut.io_dmemWrite) w64(dut.io_dmemAddr, dut.io_dmemWdata);
        dut.clock=1; dut.eval();
        if (dut.io_halted) break;
    }
    for(int i=2;i<=14;i++) std::printf("r%d=%016llx\n", i, (unsigned long long)regs[i]);
    return 0;
}
'''

NAMES = ["r0","at","v0","v1","a0","a1","a2","a3","t0","t1","t2","t3","t4","t5","t6"]
def qemu_regs(binf: Path) -> dict[int, int]:
    with tempfile.TemporaryDirectory() as qt:
        sock = f"{qt}/m.sock"
        p = subprocess.Popen(
            ["qemu-system-mips64el", "-M", "malta", "-cpu", "I6400",
             "-device", f"loader,file={binf},addr=0x00000000,force-raw=on",
             "-device", "loader,addr=0xffffffff80000000,cpu-num=0",
             "-display", "none", "-serial", "none", "-monitor", f"unix:{sock},server,nowait"],
            stdout=subprocess.DEVNULL, stderr=subprocess.DEVNULL,
        )
        try:
            for _ in range(40):
                if Path(sock).exists(): break
                time.sleep(0.05)
            s = socket.socket(socket.AF_UNIX, socket.SOCK_STREAM)
            s.connect(sock); s.settimeout(1.0); s.recv(4096)
            out = ""; prev = None
            for _ in range(30):
                time.sleep(0.1)
                s.sendall(b"info registers\n"); time.sleep(0.05)
                cur = s.recv(16384).decode(errors="replace")
                if re.search(r"\bv0\s+(?!0000000000000000)[0-9a-f]{16}", cur) and cur == prev:
                    out = cur; break
                if re.search(r"\bv0\s+(?!0000000000000000)[0-9a-f]{16}", cur):
                    out = cur
                prev = cur
            s.sendall(b"q\n"); s.close()
        finally:
            p.terminate()
            try: p.wait(timeout=2)
            except Exception: p.kill()
    res = {}
    for idx in range(2, 15):
        nm = NAMES[idx]
        m = re.search(rf"\b{nm}\s+([0-9a-f]{{16}})", out)
        if m:
            res[idx] = int(m.group(1), 16)
    return res

def main() -> int:
    with tempfile.TemporaryDirectory() as td:
        t = Path(td)
        (t/"p.bin").write_bytes(b"".join(struct.pack("<I", w) for w in RTL_PROG))
        (t/"q.bin").write_bytes(b"".join(struct.pack("<I", w) for w in QEMU_PROG))
        (t/"tb.cpp").write_text(TB)
        env = os.environ.copy()
        env["PATH"] = f"{Path.home() / 'tools/oss-cad-suite/bin'}:{env['PATH']}" if (Path.home() / "tools/oss-cad-suite/bin").is_dir() else env['PATH']
        subprocess.run(["verilator", "--cc", "--exe", "--build", "-j", "4", "-Wno-fatal",
                        "--Mdir", str(t/"obj"), str(RTL), str(t/"tb.cpp"), "-o", "sim"],
                       env=env, check=True, stdout=subprocess.DEVNULL)
        rtl_txt = subprocess.check_output([str(t/"obj/sim"), str(t/"p.bin")], text=True)
        rtl = {int(m.group(1)): int(m.group(2), 16) for m in re.finditer(r"r(\d+)=([0-9a-f]{16})", rtl_txt)}
        q = qemu_regs(t/"q.bin")
        for r in range(2, 15):
            if rtl.get(r) != q.get(r):
                print(f"MISMATCH r{r} ({NAMES[r]}): RTL={rtl.get(r):#x} QEMU={q.get(r):#x}")
                return 1
        print("MPCORE_CHISEL_QEMU_DIFFTEST_PASS (13/13 GPRs exact match)")
        return 0

if __name__ == "__main__":
    sys.exit(main())
