#!/usr/bin/env python3
"""Supervisor OS-boot, kernel/user SYSCALL/ERET, 4-entry JTLB, fault trap, timer IRQ, and mutation kill test for MpIsaPipeline."""
import os, re, subprocess, sys, tempfile
from pathlib import Path

ROOT = Path(__file__).resolve().parent.parent
RTL = ROOT / "rtl" / "MpIsaPipeline.sv"

TB = r'''
#include <cstdint>
#include <cstdio>
#include <vector>
#include "VMpIsaPipeline.h"
#include "verilated.h"

static constexpr uint64_t BASE  = 0xffffffff80000000ULL;
static constexpr uint64_t VEC   = 0xffffffff80000100ULL;
static constexpr uint64_t VA_RW = 0xffffffff80010000ULL;
static constexpr uint64_t PA_RW = 0xffffffff80018000ULL;
static constexpr uint64_t VA_RO = 0xffffffff80020000ULL;
static constexpr uint64_t PA_RO = 0xffffffff80028000ULL;
static constexpr uint64_t VA_UN = 0xffffffff80030000ULL;

static uint32_t I(int op, int rs, int rt, int imm) { return ((op&0x3f)<<26)|((rs&0x1f)<<21)|((rt&0x1f)<<16)|(imm&0xffff); }
static void tick(VMpIsaPipeline& d) { d.clock=0; d.eval(); d.clock=1; d.eval(); }

int main(int argc, char** argv) {
    Verilated::commandArgs(argc, argv);
    std::vector<uint32_t> code(128, 0);
    auto put = [&](uint64_t addr, uint32_t insn){ code[(addr - BASE)/4] = insn; };
    put(BASE + 0x00, I(0x0f, 0, 4, 0x8001)); // lui $4, 0x8001 (VA_RW)
    put(BASE + 0x04, I(0x19, 0, 5, 0xaa));   // daddiu $5, $0, 0xaa
    put(BASE + 0x08, I(0x3f, 4, 5, 0));      // sd $5, 0($4) -> PA_RW
    put(BASE + 0x0C, 0x0000000cU);           // syscall      -> cause=1
    put(BASE + 0x10, I(0x0f, 0, 6, 0x8002)); // lui $6, 0x8002 (VA_RO)
    put(BASE + 0x14, I(0x3f, 6, 5, 0));      // sd $5, 0($6) -> RO PF cause=3
    put(BASE + 0x18, I(0x0f, 0, 7, 0x8003)); // lui $7, 0x8003 (VA_UN)
    put(BASE + 0x1C, I(0x3f, 7, 5, 0));      // sd $5, 0($7) -> unmapped PF cause=2
    put(BASE + 0x20, 0x00000000U);           // nop (timer IRQ)
    put(BASE + 0x24, 0x0000000dU);           // break -> halt
    put(VEC + 0x00,  0x42000018U);           // eret

    VMpIsaPipeline dut;
    dut.clock=0; dut.reset=1; dut.io_resetVec=BASE; dut.io_runEn=0;
    dut.io_imemRdata=0; dut.io_dmemRdata=0;
    dut.io_timerIrq=0; dut.io_trapVecIn=VEC; dut.io_mmuEn=1;
    dut.io_tlbWrValid=0; dut.io_tlbWrIdx=0; dut.io_tlbWrVpn=0; dut.io_tlbWrPpn=0; dut.io_tlbWrRo=0;
    for (int i=0;i<4;i++) tick(dut);
    dut.reset=0; dut.io_runEn = 0;
    auto wr_tlb = [&](int idx, uint64_t va, uint64_t pa, int ro){
        dut.io_tlbWrValid=1; dut.io_tlbWrIdx=idx; dut.io_tlbWrVpn=va>>12; dut.io_tlbWrPpn=pa>>12; dut.io_tlbWrRo=ro;
        tick(dut); dut.io_tlbWrValid=0;
    };
    wr_tlb(0, VA_RW, PA_RW, 0);
    wr_tlb(1, VA_RO, PA_RO, 1);
    dut.io_runEn = 1;

    bool saw_rw_pa=false, saw_sc=false, saw_ro=false, saw_un=false, saw_irq=false, ro_blk=true, un_blk=true;
    int irq_done=0;
    for (int c=0;c<60;c++) {
        dut.clock=0; dut.eval();
        uint64_t pc = dut.io_imemAddr;
        dut.io_imemRdata = (pc>=BASE && (pc-BASE)/4<code.size()) ? code[(pc-BASE)/4] : 0;
        dut.io_timerIrq = (pc == BASE+0x20 && !irq_done) ? 1 : 0;
        dut.eval();
        if (dut.io_dmemValid && dut.io_dmemWrite && dut.io_dmemAddr == PA_RW && dut.io_dmemWdata == 0xAA) saw_rw_pa=true;
        if (pc == BASE+0x14 && !saw_ro && dut.io_dmemWrite) ro_blk=false;
        if (pc == BASE+0x1C && !saw_un && dut.io_dmemWrite) un_blk=false;
        if (dut.io_trapValid) {
            if (dut.io_trapCause==1) { saw_sc=true; if (dut.io_privLevel!=1) return 11; }
            if (dut.io_trapCause==3) { saw_ro=true; dut.io_tlbWrValid=1; dut.io_tlbWrIdx=1; dut.io_tlbWrVpn=VA_RO>>12; dut.io_tlbWrPpn=PA_RO>>12; dut.io_tlbWrRo=0; }
            if (dut.io_trapCause==2) { saw_un=true; dut.io_tlbWrValid=1; dut.io_tlbWrIdx=2; dut.io_tlbWrVpn=VA_UN>>12; dut.io_tlbWrPpn=PA_RO>>12; dut.io_tlbWrRo=0; }
            if (dut.io_trapCause==7) { saw_irq=true; irq_done=1; }
        } else dut.io_tlbWrValid=0;
        dut.clock=1; dut.eval(); dut.io_tlbWrValid=0;
        if (dut.io_halted) break;
    }
    if (!saw_rw_pa) { std::puts("FAIL_TLB_RW"); return 1; }
    if (!saw_sc)    { std::puts("FAIL_SYSCALL"); return 2; }
    if (!saw_ro || !ro_blk) { std::puts("FAIL_RO_PF"); return 3; }
    if (!saw_un || !un_blk) { std::puts("FAIL_UN_PF"); return 4; }
    if (!saw_irq)   { std::puts("FAIL_IRQ"); return 5; }
    std::puts("MPCORE_SYS_OS_BOOT_PASS");
    return 0;
}
'''

def run_tb(rtl: Path, td: Path) -> subprocess.CompletedProcess:
    env = os.environ.copy()
    env["PATH"] = f"{Path.home() / 'tools/oss-cad-suite/bin'}:{env['PATH']}" if (Path.home() / "tools/oss-cad-suite/bin").is_dir() else env['PATH']
    subprocess.run(["verilator", "--cc", "--exe", "--build", "-j", "4", "-Wno-fatal",
                    "--Mdir", str(td / "obj"), str(rtl), str(td / "tb.cpp"), "-o", "sim"],
                   env=env, check=True, stdout=subprocess.DEVNULL, stderr=subprocess.DEVNULL)
    return subprocess.run([str(td / "obj/sim")], text=True, capture_output=True)

def main() -> int:
    with tempfile.TemporaryDirectory() as td:
        t = Path(td); (t / "tb.cpp").write_text(TB)
        r = run_tb(RTL, t)
        print(r.stdout.strip())
        assert r.returncode == 0 and "MPCORE_SYS_OS_BOOT_PASS" in r.stdout, r.stdout + r.stderr
        src = RTL.read_text(encoding="utf-8")
        mut_src, n = re.subn(r"assign io_dmemWrite = dWr &[^;]+;", "assign io_dmemWrite = dWr;", src, count=1)
        assert n == 1
        t2 = t / "mut"; t2.mkdir(); (t2 / "tb.cpp").write_text(TB); (t2 / "MpIsaPipeline.sv").write_text(mut_src)
        rm = run_tb(t2 / "MpIsaPipeline.sv", t2)
        assert rm.returncode != 0 and "FAIL_RO_PF" in rm.stdout, f"Mutation survived: {rm.returncode} {rm.stdout}"
        print("MPCORE_SYS_MUTATION_KILLED (FAIL_RO_PF)")
    return 0

if __name__ == "__main__":
    sys.exit(main())
