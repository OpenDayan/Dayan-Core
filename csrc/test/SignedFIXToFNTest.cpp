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

static constexpr int wI = 1;
static constexpr int wF = 23;
static constexpr int fracWidth = wI + wF;
static int errorCount = 0;

static inline void mainLoop()
{
    // For combinational logic: set input -> eval -> read output
    // We do this each cycle: drive input, eval, then compare

    float value = GenRandomFloat(1e10f);
    int64_t fixData = floatToSignedFIX(value, wI, wF);

    // Inject special edge cases at specific times
    if (sim_time == 0) fixData = 0;
    if (sim_time == 1) fixData = (1LL << (fracWidth - 1)) - 1;
    if (sim_time == 2) fixData = -(1LL << (fracWidth - 1));
    if (sim_time == 3) fixData = 1;
    if (sim_time == 4) fixData = -1;
    if (sim_time == 5) fixData = (1LL << 22);

    // Drive hardware input, then eval to propagate combinational logic
    dut->data = (int32_t)fixData;
    dut->eval();
    dut->eval(); // double eval to ensure all combinational paths settle

    // Read output
    uint32_t hwBits = dut->fp;
    float hwResult = *(float*)&hwBits;
    float expected = signedFIXToFP32(fixData, wF);

    if (expected != expected && hwResult != hwResult) {
        // Both NaN
    } else if (expected == 0.0f && hwResult == 0.0f) {
        // Both zero
    } else {
        uint32_t expBits = *(uint32_t*)&expected;
        int64_t diff = (int64_t)expBits - (int64_t)hwBits;
        if (diff < 0) diff = -diff;
        if (diff > 1) {
            printf("FAIL @t%llu: fixData=%ld expected=0x%08x(%g) hw=0x%08x(%g) ULP=%lld\n",
                   sim_time, (long)fixData, expBits, expected, hwBits, hwResult, diff);
            errorCount++;
            if (errorCount >= 10) stopFlag = 3;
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
