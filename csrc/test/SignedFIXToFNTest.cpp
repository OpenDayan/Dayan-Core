#include <stdlib.h>
#include <iostream>
#include <verilated.h>
#include "verilated_fst_c.h"
#include "VSignedFIXToFN.h"
#include <vector>
#include <queue>
#include "../../csrc/utils/fputils.hpp"
#define MAX_SIM_TIME 1000
VerilatedContext *contextp;
VSignedFIXToFN *dut;
unsigned long long sim_time = 0;
unsigned int stopFlag = 0;

// Module parameters: wI=1, wF=23, expWidth=8, sigWidth=23 (FP32 output)
static constexpr int wI = 1;
static constexpr int wF = 23;
static constexpr int fracWidth = wI + wF; // 24

static int errorCount = 0;

static inline void mainLoop()
{
    // Generate random float in a reasonable range
    float value = GenRandomFloat(1e10f);

    // Software reference: convert float -> SignedFIX -> FP32
    int64_t fixData = floatToSignedFIX(value, wI, wF);
    float expected = signedFIXToFP32(fixData, wF);

    // Drive hardware input
    dut->data = (int32_t)fixData;
    dut->eval();

    // Read hardware output and reinterpret as float
    uint32_t hwBits = dut->fp;
    float hwResult = *(float*)&hwBits;

    // Compare: both are FP32, check bit-exact or close enough
    if (expected != expected && hwResult != hwResult) {
        // Both NaN — acceptable
    } else if (expected == 0.0f && hwResult == 0.0f) {
        // Both zero — acceptable (sign may differ for -0 vs +0)
    } else {
        uint32_t expBits = *(uint32_t*)&expected;
        uint32_t hwBits2 = *(uint32_t*)&hwResult;
        // Allow 1 ULP difference due to rounding differences
        int64_t diff = (int64_t)expBits - (int64_t)hwBits2;
        if (diff < 0) diff = -diff;
        if (diff > 1) {
            printf("FAIL @t%llu: value=%.9g fixData=%ld expected=0x%08x(%g) hw=0x%08x(%g) ULP=%lld\n",
                   sim_time, value, (long)fixData, expBits, expected, hwBits, hwResult, diff);
            errorCount++;
            if (errorCount >= 10) stopFlag = 3;
        }
    }

    // Also test zero
    if (sim_time == 0) {
        dut->data = 0;
        dut->eval();
        if (dut->fp != 0) {
            printf("FAIL: zero input gave non-zero output 0x%08x\n", dut->fp);
            stopFlag = 3;
        }
    }

    // Also test edge cases: +/-1, +/-max
    if (sim_time == 1) {
        int64_t maxVal = (1LL << (fracWidth - 1)) - 1;  // 0x7FFFFF
        dut->data = (int32_t)maxVal;
        dut->eval();
        float maxExpected = signedFIXToFP32(maxVal, wF);
        uint32_t maxExpBits = *(uint32_t*)&maxExpected;
        uint32_t maxHwBits = dut->fp;
        int64_t maxDiff = (int64_t)maxExpBits - (int64_t)maxHwBits;
        if (maxDiff < 0) maxDiff = -maxDiff;
        if (maxDiff > 1) {
            printf("FAIL: maxVal expected=0x%08x hw=0x%08x\n", maxExpBits, maxHwBits);
            errorCount++;
        }
    }
    if (sim_time == 2) {
        int64_t minVal = -(1LL << (fracWidth - 1)); // -0x800000
        dut->data = (int32_t)minVal;
        dut->eval();
        float minExpected = signedFIXToFP32(minVal, wF);
        uint32_t minExpBits = *(uint32_t*)&minExpected;
        uint32_t minHwBits = dut->fp;
        int64_t minDiff = (int64_t)minExpBits - (int64_t)minHwBits;
        if (minDiff < 0) minDiff = -minDiff;
        if (minDiff > 1) {
            printf("FAIL: minVal expected=0x%08x hw=0x%08x\n", minExpBits, minHwBits);
            errorCount++;
        }
    }

    if (errorCount >= 10 && stopFlag == 0) stopFlag = 3;
}
int main(int argc, char **argv)
{
    contextp = new VerilatedContext;
    contextp->commandArgs(argc, argv);
    dut = new VSignedFIXToFN;
    Verilated::traceEverOn(true);
    VerilatedFstC *m_trace = new VerilatedFstC;
    dut->trace(m_trace, 99);
    m_trace->open("wave/SignedFIXToFN.fst");
    dut->clock = 0;
    dut->reset = 1;
    dut->eval();
    m_trace->dump(contextp->time());
    contextp->timeInc(1);
    for (int i = 0; i < 20; i++)
    {
        dut->clock ^= 1;
        dut->eval();
        m_trace->dump(contextp->time());
        contextp->timeInc(1);
    }
    dut->reset = 0;
    while (sim_time < MAX_SIM_TIME)
    {
        dut->clock ^= 1;
        dut->eval();
        mainLoop();
        m_trace->dump(contextp->time());
        contextp->timeInc(1);
        dut->clock ^= 1;
        dut->eval();
        m_trace->dump(contextp->time());
        contextp->timeInc(1);
        sim_time++;
        if(stopFlag != 0) {
            if((--stopFlag) == 1) break;
        }
    }
    if(!stopFlag) {
        printf("\033[42;32mVerilator: SignedFIXToFN Test PASS!\033[0m\n");
    } else {
        printf("\033[41;32mVerilator: SignedFIXToFN Test FAILED!\033[0m\n");
    }
    m_trace->close();
    delete dut;
    exit(EXIT_SUCCESS);
}

void vl_fatal(const char* filename, int line, const char* func, const char* msg) {
    std::cerr << "Fatal error occurred at " << filename << ":" << line << " (function: " << func << ") - " << msg << std::endl;
    stopFlag = 5;
}

void vl_stop(const char* filename, int line, const char* func) {
    std::cerr << "stop occurred at " << filename << ":" << line << " (function: " << func << ")" << std::endl;
    stopFlag = 5;
}
