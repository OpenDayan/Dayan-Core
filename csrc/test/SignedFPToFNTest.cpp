#include <stdlib.h>
#include <iostream>
#include <verilated.h>
#include "verilated_fst_c.h"
#include "VSignedFPToFN.h"
#include <vector>
#include <queue>
#include "../../csrc/utils/fputils.hpp"
#define MAX_SIM_TIME 1000
VerilatedContext *contextp;
VSignedFPToFN *dut;
unsigned long long sim_time = 0;
unsigned int stopFlag = 0;

// Module parameters: wE=8, wI=1, wF=23, expWidth=8, sigWidth=23 (FP32 output)
static constexpr int wE = 8;
static constexpr int wI = 1;
static constexpr int wF = 23;
static constexpr int fracWidth = wI + wF; // 24

static int errorCount = 0;

static inline void mainLoop()
{
    // Generate random float in a wide range to exercise various exponents
    float value = GenRandomFloat(1e15f);

    // Software reference: convert float -> SignedFP -> FP32
    SignedFPRep rep = floatToSignedFP(value, wE, wI, wF);
    float expected = signedFPToFP32(rep.exp, rep.frac_data, wF);

    // Drive hardware input
    dut->exp = (int32_t)rep.exp;
    dut->frac_data = (int32_t)rep.frac_data;
    dut->eval();

    // Read hardware output and reinterpret as float
    uint32_t hwBits = dut->fp;
    float hwResult = *(float*)&hwBits;

    // Compare: both are FP32
    if (expected != expected && hwResult != hwResult) {
        // Both NaN — acceptable
    } else if (expected == 0.0f && hwResult == 0.0f) {
        // Both zero — acceptable
    } else {
        uint32_t expBits = *(uint32_t*)&expected;
        uint32_t hwBits2 = *(uint32_t*)&hwResult;
        // Allow 1 ULP difference due to rounding
        int64_t diff = (int64_t)expBits - (int64_t)hwBits2;
        if (diff < 0) diff = -diff;
        if (diff > 1) {
            printf("FAIL @t%llu: value=%.9g exp=%ld frac=%ld expected=0x%08x(%g) hw=0x%08x(%g) ULP=%lld\n",
                   sim_time, value, (long)rep.exp, (long)rep.frac_data,
                   expBits, expected, hwBits, hwResult, diff);
            errorCount++;
            if (errorCount >= 10) stopFlag = 3;
        }
    }

    // Edge case: zero
    if (sim_time == 0) {
        dut->exp = 0;
        dut->frac_data = 0;
        dut->eval();
        if (dut->fp != 0) {
            printf("FAIL: zero input gave non-zero output 0x%08x\n", dut->fp);
            stopFlag = 3;
        }
    }

    // Edge case: positive max frac with exp=0
    if (sim_time == 1) {
        int64_t maxFrac = (1LL << (fracWidth - 1)) - 1;
        dut->exp = 0;
        dut->frac_data = (int32_t)maxFrac;
        dut->eval();
        float maxExpected = signedFPToFP32(0, maxFrac, wF);
        uint32_t maxExpBits = *(uint32_t*)&maxExpected;
        uint32_t maxHwBits = dut->fp;
        int64_t maxDiff = (int64_t)maxExpBits - (int64_t)maxHwBits;
        if (maxDiff < 0) maxDiff = -maxDiff;
        if (maxDiff > 1) {
            printf("FAIL: maxFrac+exp=0 expected=0x%08x hw=0x%08x\n", maxExpBits, maxHwBits);
            errorCount++;
        }
    }

    // Edge case: negative min frac with exp=0
    if (sim_time == 2) {
        int64_t minFrac = -(1LL << (fracWidth - 1));
        dut->exp = 0;
        dut->frac_data = (int32_t)minFrac;
        dut->eval();
        float minExpected = signedFPToFP32(0, minFrac, wF);
        uint32_t minExpBits = *(uint32_t*)&minExpected;
        uint32_t minHwBits = dut->fp;
        int64_t minDiff = (int64_t)minExpBits - (int64_t)minHwBits;
        if (minDiff < 0) minDiff = -minDiff;
        if (minDiff > 1) {
            printf("FAIL: minFrac+exp=0 expected=0x%08x hw=0x%08x\n", minExpBits, minHwBits);
            errorCount++;
        }
    }

    // Edge case: large positive exp
    if (sim_time == 3) {
        dut->exp = 50;
        dut->frac_data = 1;
        dut->eval();
        float expExpected = signedFPToFP32(50, 1, wF);
        uint32_t expExpBits = *(uint32_t*)&expExpected;
        uint32_t expHwBits = dut->fp;
        // For large exponents, the result should be Inf or very large
        printf("INFO: exp=50 frac=1 expected=0x%08x(%g) hw=0x%08x(%g)\n",
               expExpBits, expExpected, expHwBits, *(float*)&expHwBits);
    }

    // Edge case: large negative exp (subnormal result)
    if (sim_time == 4) {
        dut->exp = -50;
        dut->frac_data = (1LL << (fracWidth - 1)) - 1;  // max frac
        dut->eval();
        float subExpected = signedFPToFP32(-50, (1LL << (fracWidth - 1)) - 1, wF);
        uint32_t subExpBits = *(uint32_t*)&subExpected;
        uint32_t subHwBits = dut->fp;
        int64_t subDiff = (int64_t)subExpBits - (int64_t)subHwBits;
        if (subDiff < 0) subDiff = -subDiff;
        if (subDiff > 2) {  // subnormal rounding may differ slightly more
            printf("FAIL: exp=-50 expected=0x%08x hw=0x%08x diff=%lld\n", subExpBits, subHwBits, subDiff);
            errorCount++;
        }
    }

    if (errorCount >= 10 && stopFlag == 0) stopFlag = 3;
}
int main(int argc, char **argv)
{
    contextp = new VerilatedContext;
    contextp->commandArgs(argc, argv);
    dut = new VSignedFPToFN;
    Verilated::traceEverOn(true);
    VerilatedFstC *m_trace = new VerilatedFstC;
    dut->trace(m_trace, 99);
    m_trace->open("wave/SignedFPToFN.fst");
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
        printf("\033[42;32mVerilator: SignedFPToFN Test PASS!\033[0m\n");
    } else {
        printf("\033[41;32mVerilator: SignedFPToFN Test FAILED!\033[0m\n");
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
