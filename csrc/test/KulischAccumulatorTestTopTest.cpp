#include <stdlib.h>
#include <iostream>
#include <verilated.h>
#include "verilated_fst_c.h"
#include "VKulischAccumulatorTestTop.h"
#include <vector>
#include <queue>
#include <cstring>
#include <cmath>
#define MAX_SIM_TIME 1000
VerilatedContext *contextp;
VKulischAccumulatorTestTop *dut;
unsigned long long sim_time = 0;
unsigned int stopFlag = 0;

static int errorCount = 0;

// Reference: accumulate 4 floats in double precision, round back to float.
// The Kulisch accumulator uses much wider internal precision (70-bit sig),
// but the final output is FP32, so double-precision (53-bit) reference
// summation is sufficient for verifying the rounded result.
static inline float refAcc4(const float* vals) {
    double sum = 0.0;
    for (int i = 0; i < 4; i++) sum += (double)vals[i];
    return (float)sum;
}

static inline void mainLoop()
{
    // Generate 4 random floats with wide dynamic range
    float vals[4];
    for (int i = 0; i < 4; i++) {
        vals[i] = (float)((double)(rand() - RAND_MAX/2) * 1e6 / (double)RAND_MAX);
    }

    float expected = refAcc4(vals);

    // Drive inputs
    uint32_t bits;
    std::memcpy(&bits, &vals[0], sizeof(float)); dut->io_in_0 = bits;
    std::memcpy(&bits, &vals[1], sizeof(float)); dut->io_in_1 = bits;
    std::memcpy(&bits, &vals[2], sizeof(float)); dut->io_in_2 = bits;
    std::memcpy(&bits, &vals[3], sizeof(float)); dut->io_in_3 = bits;
    dut->eval();

    // Read output
    uint32_t hwBits = dut->io_out;
    float hwResult;
    std::memcpy(&hwResult, &hwBits, sizeof(float));

    // Compare
    if (std::isnan(expected) && std::isnan(hwResult)) {
        // Both NaN — acceptable
    } else if (expected == 0.0f && hwResult == 0.0f) {
        // Both zero — acceptable (sign may differ)
    } else {
        uint32_t expBits;
        std::memcpy(&expBits, &expected, sizeof(float));
        int64_t diff = (int64_t)expBits - (int64_t)hwBits;
        if (diff < 0) diff = -diff;
        // Allow 2 ULP tolerance for rounding differences
        if (diff > 2) {
            printf("FAIL @t%llu: in=[%.9g, %.9g, %.9g, %.9g] expected=0x%08x(%.9g) hw=0x%08x(%.9g) ULP=%ld\n",
                   sim_time, vals[0], vals[1], vals[2], vals[3],
                   expBits, expected, hwBits, hwResult, (long)diff);
            errorCount++;
            if (errorCount >= 10) stopFlag = 3;
        }
    }

    // Edge case: all zeros
    if (sim_time == 0) {
        dut->io_in_0 = 0; dut->io_in_1 = 0; dut->io_in_2 = 0; dut->io_in_3 = 0;
        dut->eval();
        if (dut->io_out != 0) {
            printf("FAIL: all-zero input gave non-zero output 0x%08x\n", dut->io_out);
            errorCount++;
        }
    }

    // Edge case: cancellation (wide dynamic range)
    if (sim_time == 1) {
        float big = 1e10f, small = 1.0f, negBig = -1e10f;
        uint32_t bB, bS, bN;
        std::memcpy(&bB, &big, sizeof(float)); dut->io_in_0 = bB;
        std::memcpy(&bS, &small, sizeof(float)); dut->io_in_1 = bS;
        std::memcpy(&bN, &negBig, sizeof(float)); dut->io_in_2 = bN;
        dut->io_in_3 = 0;
        dut->eval();
        float expF = (float)((double)big + (double)small + (double)negBig);
        uint32_t hw = dut->io_out;
        float hwF; std::memcpy(&hwF, &hw, sizeof(float));
        uint32_t eB; std::memcpy(&eB, &expF, sizeof(float));
        int64_t d = (int64_t)eB - (int64_t)hw;
        if (d < 0) d = -d;
        if (d > 2) {
            printf("FAIL: cancel test exp=%.9g(0x%08x) hw=%.9g(0x%08x) ULP=%ld\n", expF, eB, hwF, hw, (long)d);
            errorCount++;
        }
    }

    // Edge case: overflow
    if (sim_time == 2) {
        float big = 1e38f;
        uint32_t bB;
        std::memcpy(&bB, &big, sizeof(float));
        dut->io_in_0 = bB; dut->io_in_1 = bB; dut->io_in_2 = bB; dut->io_in_3 = bB;
        dut->eval();
        float hwF; std::memcpy(&hwF, &dut->io_out, sizeof(float));
        printf("INFO: overflow (4x1e38) hw=0x%08x(%.9g)\n", dut->io_out, hwF);
    }

    if (errorCount >= 10 && stopFlag == 0) stopFlag = 3;
}

int main(int argc, char **argv)
{
    contextp = new VerilatedContext;
    contextp->commandArgs(argc, argv);
    dut = new VKulischAccumulatorTestTop;
    Verilated::traceEverOn(true);
    VerilatedFstC *m_trace = new VerilatedFstC;
    dut->trace(m_trace, 99);
    m_trace->open("wave/KulischAccumulatorTestTop.fst");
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
        printf("\033[42;32mVerilator: KulischAccumulatorTestTop Test PASS!\033[0m\n");
    } else {
        printf("\033[41;32mVerilator: KulischAccumulatorTestTop Test FAILED!\033[0m\n");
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
