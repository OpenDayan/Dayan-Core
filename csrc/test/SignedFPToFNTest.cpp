#include <stdlib.h>
#include <iostream>
#include <cstring>
#include <cmath>
#include <verilated.h>
#include "verilated_fst_c.h"
#include "VSignedFPToFN.h"
#include "../../csrc/utils/fputils.hpp"

#define MAX_SIM_TIME 50000
VerilatedContext *contextp;
VSignedFPToFN *dut;
VerilatedFstC  *m_trace;
unsigned long long sim_time = 0;
unsigned int stopFlag = 0;

// Module parameters: wE=8, wI=1, wF=23, expWidth=8, sigWidth=24 (FP32 output)
static constexpr int wE = 8;
static constexpr int wI = 1;
static constexpr int wF = 23;
static constexpr int fracWidth = wI + wF;                      // 24
static constexpr int64_t maxFrac = (1LL << (fracWidth - 1)) - 1;    //  2^23 - 1
static constexpr int64_t minFrac = -(1LL << (fracWidth - 1));       // -2^23
static constexpr int64_t maxExp = (1LL << (wE - 1)) - 1;            //  127
static constexpr int64_t minExp = -(1LL << (wE - 1));               // -128
static int errorCount = 0;
static int okCount = 0;

// ================= Clamp + Apply =================
// Clamp exp and frac_data to valid ranges, return the clamped values.
static inline void clampSignedFP(int64_t in_exp, int64_t in_frac,
                                  int32_t *out_exp, int32_t *out_frac) {
    int64_t e = in_exp;
    int64_t f = in_frac;
    if (e > maxExp) e = maxExp;
    if (e < minExp) e = minExp;
    if (f > maxFrac) f = maxFrac;
    if (f < minFrac) f = minFrac;
    *out_exp  = (int32_t)e;
    *out_frac = (int32_t)f;
}

// ================= Single Cycle =================
// Apply (exp, frac_data) to DUT and compare HW output vs software reference.
// Both use the CLAMPED values that actually appear on the DUT ports.
static inline bool checkResult(int64_t clamped_exp, int64_t clamped_frac) {
    uint32_t hwBits = dut->fp;
    float hwResult;
    memcpy(&hwResult, &hwBits, sizeof(float));
    float expected = signedFPToFP32(clamped_exp, clamped_frac, wF);

    // Both NaN — OK
    if (std::isnan(expected) && std::isnan(hwResult)) return true;
    // Both zero — OK
    if (expected == 0.0f && hwResult == 0.0f) return true;
    // Both same-signed infinity
    if (std::isinf(expected) && std::isinf(hwResult) &&
        std::signbit(expected) == std::signbit(hwResult)) return true;

    uint32_t expBits;
    memcpy(&expBits, &expected, sizeof(uint32_t));
    int64_t diff = (int64_t)expBits - (int64_t)hwBits;
    if (diff < 0) diff = -diff;
    if (diff <= 1) return true;  // Allow ±1 ULP

    printf("FAIL @t%llu: exp=%ld frac=%ld (0x%06lx) expected=0x%08x(%g) hw=0x%08x(%g) ULP=%lld\n",
           (unsigned long long)sim_time, (long)clamped_exp, (long)clamped_frac,
           (unsigned long)(uint32_t)clamped_frac & ((1u << fracWidth) - 1),
           expBits, expected, hwBits, hwResult, (long long)diff);
    return false;
}

static inline void clockStep(int64_t exp_val, int64_t frac_val) {
    int32_t clamped_exp, clamped_frac;
    clampSignedFP(exp_val, frac_val, &clamped_exp, &clamped_frac);
    // posedge
    dut->clock = 1;
    dut->exp       = clamped_exp;
    dut->frac_data = clamped_frac;
    dut->eval();
    m_trace->dump(contextp->time());
    contextp->timeInc(1);
    // negedge
    dut->clock = 0;
    dut->eval();
    if (checkResult(clamped_exp, clamped_frac)) okCount++;
    else {
        errorCount++;
        if (errorCount >= 20) stopFlag = 3;
    }
    m_trace->dump(contextp->time());
    contextp->timeInc(1);
    sim_time++;
}

// ================= Phase 1: Edge Cases =================
static void phase1_edgeCases() {
    printf("[Phase 1] Testing edge cases...\n");

    // Zero: exp=0, frac=0
    clockStep(0, 0);

    // Zero with various exponents (should still give zero)
    for (int64_t e = -10; e <= 10; e += 10) {
        clockStep(e, 0);
    }

    // ±1..±4 frac (exp=0)
    for (int64_t f = -4; f <= 4; f++) {
        if (f == 0) continue;
        clockStep(0, f);
    }

    // Exact powers of 2 frac with exp=0
    for (int k = 0; k <= 22; k++) {
        clockStep(0,  1LL << k);
        clockStep(0, -(1LL << k));
    }

    // Extreme frac values
    clockStep(0, maxFrac);
    clockStep(0, minFrac);
    clockStep(0, maxFrac - 1);
    clockStep(0, minFrac + 1);

    // Fraction patterns
    clockStep(0, 0x555555);
    clockStep(0, 0x7fffff);
    clockStep(0, 0x400000);
    clockStep(0, 0x400001);
    clockStep(0, 0x3fffff);

    // Powers of 2 frac with varying exponent
    for (int e_idx = 0; e_idx <= 6; e_idx++) {
        int64_t e = -30 + e_idx * 10;  // -30, -20, ..., +30
        clockStep(e, 1LL << 10);       // decent magnitude
        clockStep(e, -(1LL << 10));
        clockStep(e, 1LL);             // small magnitude
        clockStep(e, -1LL);
    }

    // Extreme exponent values
    clockStep(127, 1);         // max exponent
    clockStep(-128, 1);        // min exponent
    clockStep(127, (1LL << 22)); // max exp + large frac
    clockStep(-128, (1LL << 22));

    // Overflow cases
    clockStep(120, maxFrac);
    clockStep(-120, maxFrac);

    printf("  Edge cases: %d ok, %d fail\n", okCount, errorCount);
}

// ================= Phase 2: Exponent Sweep =================
static void phase2_exponentSweep() {
    printf("[Phase 2] Exponent sweep...\n");

    // Sweep through all practical exponent values with key frac values
    for (int64_t e = -127; e <= 127; e += 8) {
        // Large magnitude frac
        clockStep(e, 1LL << 22);
        clockStep(e, -(1LL << 22));
        // Medium magnitude frac
        clockStep(e, 1LL << 10);
        clockStep(e, -(1LL << 10));
        // Small magnitude frac
        clockStep(e, 1LL);
        clockStep(e, -1LL);
        // Edge frac values
        clockStep(e, maxFrac);
        if (stopFlag) return;
    }

    printf("  Exponent sweep: %d ok, %d fail\n", okCount, errorCount);
}

// ================= Phase 3: Systematic Sweep =================
static void phase3_systematicSweep() {
    printf("[Phase 3] Systematic sweep through all leading positions × exponents...\n");

    // For each leading position with various exponent offsets
    for (int leadPos = 0; leadPos < fracWidth; leadPos++) {
        int64_t base = 1LL << leadPos;
        if (base > maxFrac) base = maxFrac;

        // Same exponent scenarios for each leadPos
        int64_t exps[] = { -20, -10, -5, 0, 5, 10, 20 };
        for (int ei = 0; ei < 7; ei++) {
            // Exact power of 2
            clockStep(exps[ei], base);
            clockStep(exps[ei], -base);

            // base + half
            if (leadPos >= 1) {
                clockStep(exps[ei], base + (1LL << (leadPos - 1)));
                clockStep(exps[ei], -(base + (1LL << (leadPos - 1))));
            }

            // base with all lower bits set
            if (leadPos > 0) {
                int64_t fullTail = base | ((1LL << leadPos) - 1);
                if (fullTail <= maxFrac) {
                    clockStep(exps[ei], fullTail);
                    clockStep(exps[ei], -fullTail);
                }
            }
        }
        if (stopFlag) return;
    }

    // Sweep near power-of-2 boundaries with frac
    for (int leadPos = 1; leadPos < fracWidth; leadPos++) {
        int64_t boundary = 1LL << leadPos;
        for (int64_t offset = -8; offset <= 8; offset++) {
            int64_t f = boundary + offset;
            if (f > 0 && f <= maxFrac) {
                clockStep(0, f);
                clockStep(0, -f);
            }
        }
        if (stopFlag) return;
    }

    printf("  Systematic sweep: %d ok, %d fail\n", okCount, errorCount);
}

// ================= Phase 4: Exhaustive Near-Zero =================
static void phase4_nearZero() {
    printf("[Phase 4] Exhaustive near-zero: exp=0, frac=[-4096, +4096]...\n");
    for (int64_t f = -4096; f <= 4096; f++) {
        clockStep(0, f);
        if (stopFlag) break;
    }

    // Small exponents with small frac
    printf("  Near-zero with varying exp...\n");
    for (int64_t e = -10; e <= 10; e++) {
        for (int64_t f = -64; f <= 64; f++) {
            clockStep(e, f);
        }
        if (stopFlag) break;
    }

    printf("  Near-zero: %d ok, %d fail\n", okCount, errorCount);
}

// ================= Phase 5: High-Density Random =================
static void phase5_random() {
    printf("[Phase 5] High-density random (~%d tests)...\n",
           (int)(MAX_SIM_TIME - sim_time - 10));
    srand(42);

    while (sim_time < MAX_SIM_TIME - 10 && !stopFlag) {
        int64_t e, f;
        int strategy = rand() % 6;
        switch (strategy) {
            case 0: { // Random float → SignedFP
                float value = GenRandomFloat(1e6f);
                SignedFPRep rep = floatToSignedFP(value, wE, wI, wF);
                e = rep.exp;
                f = rep.frac_data;
                break;
            }
            case 1: { // Power-of-2 frac with random tail
                int lp = rand() % fracWidth;
                f = 1LL << lp;
                if (lp > 0) f |= (int64_t)((uint64_t)rand() & ((1ULL << lp) - 1));
                if (rand() & 1) f = -f;
                e = (rand() % 255) - 127;  // full exponent range
                break;
            }
            case 2: { // Small magnitude
                f = (int64_t)(rand() % (1 << 12));
                if (rand() & 1) f = -f;
                e = (rand() % 51) - 25;    // -25..+25
                break;
            }
            case 3: { // Exact FP32 power-of-2 target
                int uexp = (rand() % 255) - 127;
                int sa = uexp + wF;
                if (sa >= 0 && sa < fracWidth) {
                    f = 1LL << sa;
                    e = 0;
                } else {
                    f = rand() % (1 << 12);
                    e = (rand() % 51) - 25;
                }
                if (rand() & 1) f = -f;
                break;
            }
            case 4: { // Large exponents
                f = 1LL << (rand() % 23);
                if (rand() & 1) f = -f;
                e = rand() & 1 ? maxExp - (rand() % 10) : minExp + (rand() % 10);
                break;
            }
            case 5: { // Near frac saturation
                f = rand() & 1 ? maxFrac - (rand() % 100) : minFrac + (rand() % 100);
                e = (rand() % 51) - 25;
                break;
            }
            default:
                f = rand();
                e = 0;
        }
        // Clamp
        if (e > maxExp) e = maxExp; if (e < minExp) e = minExp;
        if (f > maxFrac) f = maxFrac; if (f < minFrac) f = minFrac;
        clockStep(e, f);
    }
    printf("  Random: %d ok, %d fail\n", okCount, errorCount);
}

// ================= Main =================
int main(int argc, char **argv) {
    contextp = new VerilatedContext;
    contextp->commandArgs(argc, argv);
    dut = new VSignedFPToFN;
    Verilated::traceEverOn(true);
    m_trace = new VerilatedFstC;
    dut->trace(m_trace, 99);
    m_trace->open("wave/SignedFPToFN.fst");

    // Reset sequence
    dut->clock = 0;
    dut->reset = 1;
    dut->exp       = 0;
    dut->frac_data = 0;
    for (int i = 0; i < 10; i++) {
        dut->clock ^= 1;
        dut->eval();
        m_trace->dump(contextp->time());
        contextp->timeInc(1);
    }
    dut->reset = 0;
    for (int i = 0; i < 5; i++) {
        dut->clock ^= 1;
        dut->eval();
        m_trace->dump(contextp->time());
        contextp->timeInc(1);
    }

    // ===== Test Phases =====
    phase1_edgeCases();
    if (!stopFlag) phase2_exponentSweep();
    if (!stopFlag) phase3_systematicSweep();
    if (!stopFlag) phase4_nearZero();
    if (!stopFlag) phase5_random();

    // ===== Summary =====
    printf("\n========== Test Summary ==========\n");
    printf("Total: %d passed, %d errors\n", okCount, errorCount);
    if (errorCount == 0) {
        printf("\033[42;32mVerilator: SignedFPToFN Test PASS!\033[0m\n");
    } else {
        printf("\033[41;32mVerilator: SignedFPToFN Test FAILED (%d errors)!\033[0m\n", errorCount);
    }
    m_trace->close();
    delete dut;
    delete m_trace;
    delete contextp;
    return errorCount == 0 ? EXIT_SUCCESS : EXIT_FAILURE;
}

void vl_fatal(const char* filename, int line, const char* func, const char* msg) {
    std::cerr << "Fatal: " << filename << ":" << line << " " << func << " " << msg << std::endl;
    stopFlag = 5;
}
void vl_stop(const char* filename, int line, const char* func) {
    std::cerr << "Stop: " << filename << ":" << line << " " << func << std::endl;
    stopFlag = 5;
}
