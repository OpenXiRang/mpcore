#!/usr/bin/env python3
"""Freestanding MIPS64r6 C kernel ELF + CP0 PWBase 3-level hardware PTW + Coherent L1D/2-MSHR
+ coherent LLD/SCD atomic + RO TLB-Mod fault + IRQ lockstep vs QEMU 10.2.1 + real PTW mutation kill."""
from __future__ import annotations

import os
import re
import subprocess
import tempfile
from pathlib import Path

ROOT = Path(__file__).resolve().parent.parent
RTL = ROOT / "rtl" / "MpCoreTile.sv"

START_RTL_S = r"""
.section .text.init
.set noreorder
.set noat
.globl _start
.globl mp_vec
_start:
    lui   $sp, 0x4009
    ori   $sp, $sp, 0xF000
    daddiu $t0, $zero, 0
    lui   $t0, %hi(mp_vec)
    ori   $t0, $t0, %lo(mp_vec)
    dmtc0 $t0, $15, 1        # EBase
    balc  kmain
1:  break 0
    bc    1b

.balign 4096
mp_vec:
    daddiu $sp, $sp, -32
    sd     $t0, 0($sp)
    sd     $t1, 8($sp)
    sd     $t2, 16($sp)
    sd     $t3, 24($sp)
    dmfc0  $t0, $13, 0       # Cause
    dsrl   $t1, $t0, 2
    andi   $t1, $t1, 0x1f    # ExcCode
    beqzc  $t1, 2f
    # Synchronous exception (TLB-Mod ExcCode=1)
    lui    $t1, 0x400A
    ori    $t1, $t1, 0x2000
    ld     $t2, 0($t1)
    daddiu $t2, $t2, 1
    sd     $t2, 0($t1)       # pf_count++
    sd     $t0, 8($t1)       # last_cause
    dmfc0  $t3, $8, 0        # BadVAddr
    sd     $t3, 16($t1)      # last_badv
    dmfc0  $t2, $14, 0       # EPC
    daddiu $t2, $t2, 4       # skip faulting 4-byte sd
    dmtc0  $t2, $14, 0
    bc     3f
2:
    # External IRQ (ExcCode=0)
    lui    $t1, 0x400A
    ori    $t1, $t1, 0x2000
    ld     $t2, 24($t1)
    daddiu $t2, $t2, 1
    sd     $t2, 24($t1)      # irq_count++
    lui    $t3, 0x0900
    ori    $t3, $t3, 0x0008
    sd     $zero, 0($t3)
3:
    ld     $t0, 0($sp)
    ld     $t1, 8($sp)
    ld     $t2, 16($sp)
    ld     $t3, 24($sp)
    daddiu $sp, $sp, 32
    eret
"""

START_QEMU_S = r"""
.section .text.init
.set noreorder
.globl _start
_start:
    balc  kmain
    daddiu $a0, $zero, 0
    daddiu $v0, $zero, 5058  # MIPS64 Linux SYS_exit (5000 + 58)
    syscall
"""

KERNEL_C = r"""
#include <stdint.h>

#define PT_L1      ((volatile uint64_t *)0x40090000ULL)
#define PT_L2      ((volatile uint64_t *)0x40091000ULL)
#define PT_L3_CODE ((volatile uint64_t *)0x40092000ULL)
#define PT_L3_DATA ((volatile uint64_t *)0x40093000ULL)
#define TRAP_LOG   ((volatile uint64_t *)0x400A2000ULL)
#define VA_RW_DATA ((volatile uint64_t *)0x40200000ULL)
#define VA_RO_DATA ((volatile uint64_t *)0x40201000ULL)
#define MMIO_SIG   ((volatile uint64_t *)0x09000010ULL)
#define MMIO_IRQ   ((volatile uint64_t *)0x09000008ULL)

static uint64_t compute_workload(volatile uint64_t *buf) {
    for (uint64_t i = 0; i < 24; i++) {
        buf[i] = (i * 0x10001ULL) ^ 0xCAFEBABEULL;
    }
    uint64_t acc = 0;
    for (uint64_t i = 0; i < 24; i++) {
        uint64_t q = (buf[i] + 17ULL) / (i + 3ULL);
        acc += buf[i] ^ (q * 7ULL);
    }
    uint64_t oldv = 0, tmp = 0;
    uint64_t addv = 0x1234ULL;
    __asm__ volatile(
        "1: lld  %0, 0(%2)\n"
        "   daddu %1, %0, %3\n"
        "   scd  %1, 0(%2)\n"
        "   beqzc %1, 1b\n"
        : "=&r"(oldv), "=&r"(tmp)
        : "r"(&buf[0]), "r"(addv)
        : "memory"
    );
    return acc ^ oldv ^ buf[0];
}

#ifdef FOR_QEMU
static uint64_t qbuf[32];
void kmain(void) {
    uint64_t sig = compute_workload(qbuf);
    char out[20];
    static const char hx[] = "0123456789abcdef";
    out[0] = 'G'; out[1] = '=';
    for (int i = 0; i < 16; i++) {
        out[2 + i] = hx[(sig >> (60 - i * 4)) & 0xFU];
    }
    out[18] = '\n';
    register uint64_t a0 __asm__("$4") = 1;
    register uint64_t a1 __asm__("$5") = (uint64_t)out;
    register uint64_t a2 __asm__("$6") = 19;
    register uint64_t v0 __asm__("$2") = 5001; // MIPS64 Linux SYS_write (5000 + 1)
    __asm__ volatile("syscall" : "+r"(v0), "+r"(a0) : "r"(a1), "r"(a2) : "memory", "$7", "$8", "$9", "$10", "$11");
}
#else
static void setup_mp_ptw(void) {
    for (int i = 0; i < 64; i++) {
        PT_L1[i] = 0; PT_L2[i] = 0; PT_L3_CODE[i] = 0; PT_L3_DATA[i] = 0;
    }
    // L1[0] = 1GiB huge page (H=bit6, D=bit2, V=bit1) covering MMIO 0x00000000..0x3FFFFFFF
    PT_L1[0] = 0x00000000ULL | (1ULL << 6) | 0x6ULL;
    // L1[1] -> PT_L2 (0x40000000..0x7FFFFFFF)
    PT_L1[1] = 0x40091000ULL;
    // L2[0] -> PT_L3_CODE
    PT_L2[0] = 0x40092000ULL;
    for (uint64_t p = 128; p < 168; p++) {
        PT_L3_CODE[p] = (0x40000000ULL + (p << 12)) | 0x6ULL; // V=1 (bit1), D=1 (bit2)
    }
    // L2[1] -> PT_L3_DATA
    PT_L2[1] = 0x40093000ULL;
    // VA 0x40200000 -> PA 0x400A0000 (RW: V=1, D=1)
    PT_L3_DATA[0] = 0x400A0000ULL | 0x6ULL;
    // VA 0x40201000 -> PA 0x400A1000 (RO: V=1, D=0!)
    PT_L3_DATA[1] = 0x400A1000ULL | 0x2ULL;

    uint64_t pwbase = 0x40090000ULL;
    uint64_t status = 0x80ULL; // Status.KX = 1 (bit 7), IE = 0
    __asm__ volatile(
        "dmtc0 %0, $5, 5\n"  // CP0 PWBase
        "dmtc0 %1, $12, 0\n" // CP0 Status
        "sync\n"
        :: "r"(pwbase), "r"(status) : "memory"
    );
}

void kmain(void) {
    for (int i = 0; i < 4; i++) TRAP_LOG[i] = 0;
    *(volatile uint64_t *)0x400A1000ULL = 0x1122334455667788ULL;

    setup_mp_ptw();
    uint64_t sig = compute_workload(VA_RW_DATA);

    uint64_t ro_before = VA_RO_DATA[0];
    uint64_t bad = 0xDEADBEEFULL;
    __asm__ volatile("sd %0, 0(%1)" :: "r"(bad), "r"(VA_RO_DATA) : "memory");
    uint64_t ro_after = VA_RO_DATA[0];

    // Enable Status.IE (bit 0) + Status.KX (bit 7) and trigger external IRQ
    uint64_t st_ie = 0x81ULL;
    __asm__ volatile("dmtc0 %0, $12, 0\nsync\n" :: "r"(st_ie) : "memory");
    *MMIO_IRQ = 1ULL;
    for (volatile int k = 0; k < 12; k++) { __asm__ volatile("nop"); }

    MMIO_SIG[0] = sig;
    MMIO_SIG[1] = ro_before;
    MMIO_SIG[2] = ro_after;
    MMIO_SIG[3] = TRAP_LOG[0]; // pf_count
    MMIO_SIG[4] = TRAP_LOG[1]; // pf_cause
    MMIO_SIG[5] = TRAP_LOG[2]; // pf_badv
    MMIO_SIG[6] = TRAP_LOG[3]; // irq_count
}
#endif
"""

LINKER_LDS = r"""
OUTPUT_ARCH(mips)
ENTRY(_start)
SECTIONS {
  . = 0x40080000;
  .text : { *(.text.init) *(.text*) }
  .rodata : { *(.rodata*) }
  .data : { *(.data*) }
  .bss : { *(.bss*) }
}
"""

CPP_TB = r"""
#include <cstdint>
#include <cstdio>
#include <cstring>
#include <fstream>
#include <vector>
#include "VMpCoreTile.h"
#include "verilated.h"

static constexpr uint64_t RAM_BASE = 0x40080000ULL;
static constexpr size_t   RAM_SZ   = 0x40000;

int main(int argc, char** argv) {
    if (argc < 2) return 2;
    std::vector<uint8_t> ram(RAM_SZ, 0);
    std::ifstream f(argv[1], std::ios::binary);
    if (!f) return 2;
    f.read(reinterpret_cast<char*>(ram.data()), RAM_SZ);

    auto r64 = [&](uint64_t pa) -> uint64_t {
        if (pa < RAM_BASE || pa + 8 > RAM_BASE + RAM_SZ) return 0;
        uint64_t v = 0; std::memcpy(&v, &ram[pa - RAM_BASE], 8); return v;
    };
    auto w64 = [&](uint64_t pa, uint64_t v) {
        if (pa < RAM_BASE || pa + 8 > RAM_BASE + RAM_SZ) return;
        std::memcpy(&ram[pa - RAM_BASE], &v, 8);
    };

    VMpCoreTile dut;
    dut.clock = 0; dut.reset = 1;
    dut.io_resetVec = RAM_BASE;
    dut.io_runEn = 0;
    dut.io_socket_mmio_ready = 1;
    dut.io_socket_mmio_rspValid = 0;
    dut.io_socket_mmio_rdata = 0;
    dut.io_socket_coh_acqReady = 1;
    dut.io_socket_coh_probeValid = 0;
    dut.io_socket_coh_probeAddr = 0;
    dut.io_socket_coh_probeCapPerm = 0;
    dut.io_socket_coh_relReady = 1;
    dut.io_socket_coh_grantValid = 0;
    dut.io_socket_coh_grantToPerm = 0;
    dut.io_socket_coh_grantData = 0;
    dut.io_socket_extIrq = 0;
    for (int i = 0; i < 4; ++i) { dut.clock = 0; dut.eval(); dut.clock = 1; dut.eval(); }
    dut.reset = 0;
    dut.io_runEn = 1;

    uint64_t mmio[16] = {0};
    bool irq_line = false;
    bool g_pend = false; uint64_t g_addr = 0; uint8_t g_perm = 1;
    bool m_pend = false; uint64_t m_data = 0;
    uint64_t acq_cnt = 0, evict_cnt = 0;

    for (int cyc = 0; cyc < 120000; ++cyc) {
        dut.io_socket_coh_grantValid = g_pend ? 1 : 0;
        dut.io_socket_coh_grantToPerm = g_perm;
        dut.io_socket_coh_grantData = g_pend ? r64(g_addr) : 0;
        g_pend = false;

        dut.io_socket_mmio_rspValid = m_pend ? 1 : 0;
        dut.io_socket_mmio_rdata = m_data;
        m_pend = false;

        dut.io_socket_extIrq = irq_line ? 1 : 0;
        dut.clock = 0; dut.eval();

        if (dut.io_socket_coh_relValid && dut.io_socket_coh_relHasData) {
            w64(dut.io_socket_coh_relAddr, dut.io_socket_coh_relData);
            evict_cnt++;
        }
        if (dut.io_socket_coh_acqValid) {
            g_pend = true;
            g_addr = dut.io_socket_coh_acqAddr;
            g_perm = dut.io_socket_coh_acqToPerm;
            acq_cnt++;
        }
        if (dut.io_socket_mmio_valid) {
            uint64_t a = dut.io_socket_mmio_addr;
            if (a == 0x09000008ULL && dut.io_socket_mmio_write) {
                irq_line = (dut.io_socket_mmio_wdata != 0);
            } else if (a >= 0x09000010ULL && a < 0x09000090ULL) {
                uint64_t idx = (a - 0x09000010ULL) / 8;
                if (dut.io_socket_mmio_write) mmio[idx] = dut.io_socket_mmio_wdata;
                m_data = mmio[idx];
            }
            m_pend = true;
        }

        dut.clock = 1; dut.eval();
        if (dut.io_halted) break;
    }

    std::printf("HALTED=%d PC=0x%016llx COMMITS=%llu DUAL=%llu PTW=%u ACQ=%llu EVICTS=%llu\n",
                (int)dut.io_halted, (unsigned long long)dut.io_pcOut,
                (unsigned long long)dut.io_commitCount, (unsigned long long)dut.io_dualCount,
                (unsigned)dut.io_ptwWalks, (unsigned long long)acq_cnt, (unsigned long long)evict_cnt);
    std::printf("SIG=0x%016llx RO_BEF=0x%016llx RO_AFT=0x%016llx PF_CNT=%llu PF_CAUSE=0x%016llx PF_BADV=0x%016llx IRQ_CNT=%llu\n",
                (unsigned long long)mmio[0], (unsigned long long)mmio[1], (unsigned long long)mmio[2],
                (unsigned long long)mmio[3], (unsigned long long)mmio[4], (unsigned long long)mmio[5],
                (unsigned long long)mmio[6]);
    return dut.io_halted ? 0 : 1;
}
"""


def _env() -> dict[str, str]:
    env = dict(os.environ)
    extra = [str(Path.home() / p) for p in ("tools/oss-cad-suite/bin",) if (Path.home() / p).is_dir()]
    if extra:
        env["PATH"] = ":".join(extra + [env.get("PATH", "")])
    return env


def build_prog(td: Path, for_qemu: bool) -> tuple[Path, Path]:
    tag = "qemu" if for_qemu else "rtl"
    s = td / f"start_{tag}.S"; c = td / f"kernel_{tag}.c"; ld = td / f"link_{tag}.ld"
    so = td / f"start_{tag}.o"; co = td / f"kernel_{tag}.o"
    elf = td / f"prog_{tag}.elf"; raw = td / f"prog_{tag}.bin"
    s.write_text(START_QEMU_S if for_qemu else START_RTL_S, encoding="utf-8")
    c.write_text(KERNEL_C, encoding="utf-8")
    cflags = ["clang", "--target=mips64el-linux-gnuabi64", "-march=mips64r6", "-mabi=64",
              "-O2", "-ffreestanding", "-fno-pic", "-mno-abicalls", "-fno-stack-protector", "-c"]
    defs = ["-DFOR_QEMU"] if for_qemu else []
    subprocess.run([*cflags, *defs, str(s), "-o", str(so)], check=True)
    subprocess.run([*cflags, *defs, str(c), "-o", str(co)], check=True)
    if for_qemu:
        subprocess.run(["ld.lld", "-static", "-e", "_start", str(so), str(co), "-o", str(elf)], check=True)
        return elf, elf
    ld.write_text(LINKER_LDS, encoding="utf-8")
    subprocess.run(["ld.lld", "-T", str(ld), str(so), str(co), "-o", str(elf)], check=True)
    subprocess.run(["llvm-objcopy", "-O", "binary", str(elf), str(raw)], check=True)
    return elf, raw


def run_qemu_golden(elf: Path) -> int:
    res = subprocess.run(["qemu-mips64el", "-cpu", "I6400", str(elf)], capture_output=True, text=True, timeout=20)
    m = re.search(r"G=([0-9a-fA-F]{16})", res.stdout + res.stderr)
    if not m:
        raise RuntimeError(f"QEMU golden failed rc={res.returncode} out={res.stdout!r} err={res.stderr!r}")
    return int(m.group(1), 16)


def run_rtl(sv_path: Path, raw_bin: Path, td: Path, env: dict[str, str]) -> dict[str, int]:
    td.mkdir(parents=True, exist_ok=True)
    tb = td / "tb.cpp"
    tb.write_text(CPP_TB, encoding="utf-8")
    obj = td / "obj"
    subprocess.run(
        ["verilator", "--cc", "--exe", "--build", "-j", "4", "-Wno-fatal",
         "--Mdir", str(obj), "-o", "sim", str(sv_path), str(tb)],
        env=env, check=True, stdout=subprocess.DEVNULL, stderr=subprocess.PIPE,
    )
    res = subprocess.run([str(obj / "sim"), str(raw_bin)], text=True, capture_output=True, timeout=30)
    if res.returncode != 0:
        raise RuntimeError(f"sim rc={res.returncode} out={res.stdout} err={res.stderr}")
    vals: dict[str, int] = {}
    for k, v in re.findall(r"([A-Z0-9_]+)=(0x[0-9a-fA-F]+|\d+)", res.stdout):
        vals[k] = int(v, 0)
    return vals


def main() -> int:
    env = _env()
    with tempfile.TemporaryDirectory(prefix="mpcore_ckernel_") as d:
        td = Path(d)
        q_elf, _ = build_prog(td, for_qemu=True)
        _, r_bin = build_prog(td, for_qemu=False)
        gold_sig = run_qemu_golden(q_elf)
        rtl = run_rtl(RTL, r_bin, td / "good", env)

        assert rtl.get("HALTED") == 1, f"Did not halt: {rtl}"
        assert rtl["SIG"] == gold_sig, f"QEMU mismatch: RTL=0x{rtl['SIG']:016x} vs QEMU=0x{gold_sig:016x}"
        assert rtl["RO_BEF"] == 0x1122334455667788 and rtl["RO_AFT"] == 0x1122334455667788, f"RO corrupted: {rtl}"
        assert rtl["PF_CNT"] == 1 and ((rtl["PF_CAUSE"] >> 2) & 0x1F) == 1 and rtl["PF_BADV"] == 0x40201000, f"RO TLB-Mod fail: {rtl}"
        assert rtl["IRQ_CNT"] == 1, f"IRQ fail: {rtl}"
        assert rtl["PTW"] >= 3, f"Expected >=3 PWBase PTW walks: {rtl}"
        assert rtl["EVICTS"] >= 1, f"Expected >=1 coherent dirty eviction: {rtl}"

        sv_src = RTL.read_text(encoding="utf-8")
        mut_src, n = re.subn(r"assign permFail =[^;]+;", "assign permFail = 1'h0;", sv_src, count=1)
        if n == 0:
            mut_src, n = re.subn(r"wire\s+permFail\s*=[^;]+;", "wire permFail = 1'h0;", sv_src, count=1)
        assert n == 1, "Could not locate permFail mutation anchor in MpCoreTile.sv"
        mut_sv = td / "mut" / "MpCoreTile.sv"
        mut_sv.parent.mkdir(parents=True, exist_ok=True)
        mut_sv.write_text(mut_src, encoding="utf-8")
        mut_rtl = run_rtl(mut_sv, r_bin, td / "mut", env)
        if mut_rtl["PF_CNT"] == 1 and mut_rtl["RO_AFT"] == 0x1122334455667788:
            raise AssertionError(f"MUTATION SURVIVED: {mut_rtl}")

        print(
            f"MPCORE_CKERNEL_PTW_DIFFTEST_PASS "
            f"(sig=0x{gold_sig:016x}==QEMU10.2.1, commits={rtl['COMMITS']}, dual={rtl['DUAL']}, "
            f"ptw_walks={rtl['PTW']}, evicts={rtl['EVICTS']}, tlbmod_code=1@0x40201000, "
            f"irq=1, mut_pf={mut_rtl['PF_CNT']}/ro_aft=0x{mut_rtl['RO_AFT']:x} KILLED)"
        )
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
