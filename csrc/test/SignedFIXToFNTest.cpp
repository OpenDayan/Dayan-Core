#include <stdlib.h>
#include <iostream>
#include <cstring>
#include <cmath>
#include <verilated.h>
#include "verilated_fst_c.h"
#include "VSignedFIXToFN.h"
#include "../../csrc/utils/fputils.hpp"

#define MAX_SIM_TIME 50000
VerilatedContext *contextp;
VSignedFIXToFN *dut;
VerilatedFstC  *m_trace;
unsigned long long sim_time = 0;
unsigned int stopFlag = 0;

static constexpr int wI = 1;
static constexpr int wF = 23;
static constexpr int fracWidth = wI + wF;
static constexpr int64_t maxVal = (1LL << (fracWidth - 1)) - 1;     //  2^23 - 1
static constexpr int64_t minVal = -(1LL << (fracWidth - 1));        // -2^23
static int errorCount = 0;
static int okCount = 0;

// ================= Clamp + Apply =================
static inline int32_t clampFixData(int64_t data) {
    if (data > maxVal) return (int32_t)maxVal;
    if (data < minVal) return (int32_t)minVal;
    return (int32_t)data;
}

// ================= Single Cycle =================
// Advance one full clock cycle: set data, toggle clock, check result
static inline bool checkResult(int64_t fixData) {
    uint32_t hwBits = dut->fp;
    float hwResult;
    memcpy(&hwResult, &hwBits, sizeof(float));
    float expected = signedFIXToFP32(fixData, wF);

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

    printf("FAIL @t%llu: fixData=%ld (0x%08lx) expected=0x%08x(%g) hw=0x%08x(%g) ULP=%lld\n",
           (unsigned long long)sim_time, (long)fixData,
           (unsigned long)(uint32_t)fixData & ((1u << fracWidth) - 1),
           expBits, expected, hwBits, hwResult, (long long)diff);
    return false;
}

static inline void clockStep(int64_t fixData) {
    // Clamp and apply to DUT
    int32_t applied = clampFixData(fixData);
    // posedge
    dut->clock = 1;
    dut->data  = applied;
    dut->eval();
    m_trace->dump(contextp->time());
    contextp->timeInc(1);
    // negedge
    dut->clock = 0;
    dut->eval();
    // check on negedge after data has settled
    // Use the APPLIED (clamped) data for expected reference
    if (checkResult(applied)) okCount++;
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

    // Zero
    clockStep(0);

    // ±1..±4 (smallest values)
    for (int64_t v = -4; v <= 4; v++) clockStep(v);

    // Exact powers of two (±2^k for k in [0, 22])
    for (int k = 0; k <= 22; k++) {
        clockStep(1LL << k);
        clockStep(-(1LL << k));
    }

    // Extreme values
    clockStep(maxVal);       // +2^23-1
    clockStep(minVal);       // -2^23
    clockStep(maxVal - 1);
    clockStep(minVal + 1);
    clockStep(maxVal - 2);
    clockStep(minVal + 2);

    // Typical fraction patterns
    clockStep(0x555555);     // alternating bits
    clockStep(0x7fffff);     // max positive
    clockStep(0x400000);     // half
    clockStep(0x400001);     // half + 1
    clockStep(0x3fffff);     // half - 1

    printf("  Edge cases: %d ok, %d fail\n", okCount, errorCount);
}

// ================= Phase 2: Systematic Sweep =================
static void phase2_systematicSweep() {
    printf("[Phase 2] Systematic sweep through all leading positions...\n");

    // For each possible leading position (0 = bit0 set, 23 = bit23 set)
    for (int leadPos = 0; leadPos < fracWidth; leadPos++) {
        int64_t base = 1LL << leadPos;
        if (base > maxVal) base = maxVal;

        // base (exact power of 2)
        clockStep(base);
        clockStep(-base);

        // base + 1/2 (midpoint between powers of 2)
        if (leadPos >= 1) {
            clockStep(base + (1LL << (leadPos - 1)));
            clockStep(-(base + (1LL << (leadPos - 1))));
        }
        // base + 1/4
        if (leadPos >= 2) {
            clockStep(base + (1LL << (leadPos - 2)));
            clockStep(-(base + (1LL << (leadPos - 2))));
        }
        // base + 3/4
        if (leadPos >= 2) {
            clockStep(base + (1LL << (leadPos - 1)) + (1LL << (leadPos - 2)));
            clockStep(-(base + (1LL << (leadPos - 1)) + (1LL << (leadPos - 2))));
        }
        // base with all lower bits set
        if (leadPos > 0) {
            int64_t fullTail = base | ((1LL << leadPos) - 1);
            if (fullTail <= maxVal) {
                clockStep(fullTail);
                clockStep(-fullTail);
            }
        }
        if (stopFlag) return;
    }

    // Values straddling every power-of-2 boundary
    for (int leadPos = 1; leadPos < fracWidth; leadPos++) {
        int64_t boundary = 1LL << leadPos;
        for (int64_t offset = -8; offset <= 8; offset++) {
            int64_t v = boundary + offset;
            if (v > 0 && v <= maxVal) {
                clockStep(v);
                clockStep(-v);
            }
        }
        if (stopFlag) return;
    }

    printf("  Systematic sweep: %d ok, %d fail\n", okCount, errorCount);
}

// ================= Phase 3: Exhaustive Near-Zero =================
static void phase3_nearZero() {
    printf("[Phase 3] Exhaustive test of [-4096, +4096]...\n");
    for (int64_t v = -4096; v <= 4096; v++) {
        clockStep(v);
        if (stopFlag) break;
    }
    printf("  Near-zero: %d ok, %d fail\n", okCount, errorCount);
}

// ================= Phase 4: Dense Random =================
static void phase4_random() {
    printf("[Phase 4] High-density random (~%d tests)...\n",
           (int)(MAX_SIM_TIME - sim_time - 10));
    srand(42);

    while (sim_time < MAX_SIM_TIME - 10 && !stopFlag) {
        int64_t fixData;
        int strategy = rand() % 5;
        switch (strategy) {
            case 0: // Uniform in full range
                fixData = (int64_t)(((uint64_t)rand() << 32 | (uint64_t)rand()) % (1ULL << fracWidth));
                if (rand() & 1) fixData = -fixData;
                break;
            case 1: // Power-of-2 with random tail, biased large
                {
                    int lp = rand() % fracWidth;
                    fixData = 1LL << lp;
                    if (lp > 0) fixData |= (int64_t)((uint64_t)rand() & ((1ULL << lp) - 1));
                    if (rand() & 1) fixData = -fixData;
                }
                break;
            case 2: // Small magnitude
                fixData = (int64_t)(rand() % (1 << 12));
                if (rand() & 1) fixData = -fixData;
                break;
            case 3: // Values that map to exact power-of-2 FP results
                {
                    int uexp = (rand() % 255) - 127;
                    int sa = uexp + wF;
                    if (sa >= 0 && sa < fracWidth) fixData = 1LL << sa;
                    else fixData = rand() % (1 << 12);
                    if (rand() & 1) fixData = -fixData;
                }
                break;
            case 4: // Near saturation
                fixData = rand() & 1 ? maxVal - (rand() % 100)
                                     : minVal + (rand() % 100);
                break;
            default:
                fixData = rand();
        }
        // Clamp
        if (fixData > maxVal) fixData = maxVal;
        if (fixData < minVal) fixData = minVal;
        clockStep(fixData);
    }
    printf("  Random: %d ok, %d fail\n", okCount, errorCount);
}

// ================= Main =================
int main(int argc, char **argv) {
    contextp = new VerilatedContext;
    contextp->commandArgs(argc, argv);
    dut = new VSignedFIXToFN;
    Verilated::traceEverOn(true);
    m_trace = new VerilatedFstC;
    dut->trace(m_trace, 99);
    m_trace->open("wave/SignedFIXToFN.fst");

    // Reset sequence
    dut->clock = 0;
    dut->reset = 1;
    dut->data  = 0;
    for (int i = 0; i < 10; i++) {
        dut->clock ^= 1;
        dut->eval();
        m_trace->dump(contextp->time());
        contextp->timeInc(1);
    }
    dut->reset = 0;
    // Extra cycles to flush reset
    for (int i = 0; i < 5; i++) {
        dut->clock ^= 1;
        dut->eval();
        m_trace->dump(contextp->time());
        contextp->timeInc(1);
    }

    // ===== Test Phases =====
    phase1_edgeCases();
    if (!stopFlag) phase2_systematicSweep();
    if (!stopFlag) phase3_nearZero();
    if (!stopFlag) phase4_random();

    // ===== Summary =====
    printf("\n========== Test Summary ==========\n");
    printf("Total: %d passed, %d errors\n", okCount, errorCount);
    if (errorCount == 0) {
        printf("\033[42;32mVerilator: SignedFIXToFN Test PASS!\033[0m\n");
    } else {
        printf("\033[41;32mVerilator: SignedFIXToFN Test FAILED (%d errors)!\033[0m\n", errorCount);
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
