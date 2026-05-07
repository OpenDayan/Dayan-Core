#include <stdlib.h>
#include <iostream>
#include <verilated.h>
#include "verilated_fst_c.h"
#include "VSignedFIXFromFN.h"
#include <vector>
#include <queue>
#include "../../csrc/utils/fputils.hpp"
#define MAX_SIM_TIME 1000
VerilatedContext *contextp;
VSignedFIXFromFN *dut;
unsigned long long sim_time = 0;
unsigned int stopFlag = 0;

static int errorCount = 0;
static constexpr int wI = 1;
static constexpr int wF = 23;
static constexpr int fracWidth = wI + wF;

static inline void mainLoop()
{
    float inValue = GenRandomFloat(1e10f);
    uint32_t inBits = *(uint32_t*)&inValue;

    // Edge cases at specific times
    if (sim_time == 0) inBits = 0x00000000;            // +0
    if (sim_time == 1) inBits = 0x80000000;            // -0
    if (sim_time == 2) inBits = 0x3F800000;            // +1.0 (saturate to max)
    if (sim_time == 3) inBits = 0xBF800000;            // -1.0 (saturate to min)
    if (sim_time == 4) inBits = 0x3F000000;            // +0.5
    if (sim_time == 5) inBits = 0xBF000000;            // -0.5

    int64_t expected = fp32ToSignedFIX(inBits, wI, wF);

    dut->fp = inBits;
    dut->eval();
    dut->eval();

    // Verilator exports SInt as unsigned, manually sign-extend 24→32 bit
    int32_t hwRaw = (int32_t)dut->data;
    int32_t hwResult = (hwRaw & 0x800000) ? (hwRaw | 0xFF000000) : hwRaw;
    int64_t diff = (int64_t)hwResult - expected;
    if (diff < 0) diff = -diff;
    if (diff > 1) {
        printf("FAIL @t%llu: fp=0x%08x(%g) expected=%ld hw=%d diff=%lld\n",
               sim_time, inBits, *(float*)&inBits, (long)expected, hwResult, (long long)diff);
        errorCount++;
        if (errorCount >= 10) stopFlag = 3;
    }
}
int main(int argc, char **argv)
{
    contextp = new VerilatedContext;
    contextp->commandArgs(argc, argv);
    dut = new VSignedFIXFromFN;
    Verilated::traceEverOn(true);
    VerilatedFstC *m_trace = new VerilatedFstC;
    dut->trace(m_trace, 99);
    m_trace->open("wave/SignedFIXFromFN.fst");
    dut->clock = 0;
    dut->reset = 1;
    dut->eval();
    m_trace->dump(contextp->time());
    contextp->timeInc(1);
    for (int i = 0; i < 20; i++) {
        dut->clock ^= 1;
        dut->eval();
        m_trace->dump(contextp->time());
        contextp->timeInc(1);
    }
    dut->reset = 0;
    while (sim_time < MAX_SIM_TIME) {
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
        printf("\033[42;32mVerilator: SignedFIXFromFN Test PASS!\033[0m\n");
    } else {
        printf("\033[41;32mVerilator: SignedFIXFromFN Test FAILED!\033[0m\n");
    }
    m_trace->close();
    delete dut;
    exit(EXIT_SUCCESS);
}
void vl_fatal(const char* filename, int line, const char* func, const char* msg) {
    std::cerr << "Fatal: " << filename << ":" << line << " " << func << " " << msg << std::endl;
    stopFlag = 5;
}
void vl_stop(const char* filename, int line, const char* func) {
    std::cerr << "Stop: " << filename << ":" << line << " " << func << std::endl;
    stopFlag = 5;
}
