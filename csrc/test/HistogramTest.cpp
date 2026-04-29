#include <stdlib.h>
#include <iostream>
#include <verilated.h>
#include "verilated_fst_c.h"
#include "VHistogram.h"
#include <vector>
#include <queue>
#include <array>
#include <cstring>
#define MAX_SIM_TIME 1000
VerilatedContext *contextp;
VHistogram *dut;
unsigned long long sim_time = 0;
unsigned int stopFlag = 0;

static inline void mainLoop()
{
    static std::queue<std::array<uint32_t, 64>> result;
    std::array<uint32_t, 64> expected;
    expected.fill(0);

    uint32_t inputs[32];
    const uint8_t shift = 0;
    const uint32_t mask = 0x3F;

    dut->io_inValid = 1;
    dut->io_inShift = shift;
    dut->io_inMask  = mask;

    // Drive 32 random inputs
    inputs[0]  = rand(); dut->io_in_0  = inputs[0];
    inputs[1]  = rand(); dut->io_in_1  = inputs[1];
    inputs[2]  = rand(); dut->io_in_2  = inputs[2];
    inputs[3]  = rand(); dut->io_in_3  = inputs[3];
    inputs[4]  = rand(); dut->io_in_4  = inputs[4];
    inputs[5]  = rand(); dut->io_in_5  = inputs[5];
    inputs[6]  = rand(); dut->io_in_6  = inputs[6];
    inputs[7]  = rand(); dut->io_in_7  = inputs[7];
    inputs[8]  = rand(); dut->io_in_8  = inputs[8];
    inputs[9]  = rand(); dut->io_in_9  = inputs[9];
    inputs[10] = rand(); dut->io_in_10 = inputs[10];
    inputs[11] = rand(); dut->io_in_11 = inputs[11];
    inputs[12] = rand(); dut->io_in_12 = inputs[12];
    inputs[13] = rand(); dut->io_in_13 = inputs[13];
    inputs[14] = rand(); dut->io_in_14 = inputs[14];
    inputs[15] = rand(); dut->io_in_15 = inputs[15];
    inputs[16] = rand(); dut->io_in_16 = inputs[16];
    inputs[17] = rand(); dut->io_in_17 = inputs[17];
    inputs[18] = rand(); dut->io_in_18 = inputs[18];
    inputs[19] = rand(); dut->io_in_19 = inputs[19];
    inputs[20] = rand(); dut->io_in_20 = inputs[20];
    inputs[21] = rand(); dut->io_in_21 = inputs[21];
    inputs[22] = rand(); dut->io_in_22 = inputs[22];
    inputs[23] = rand(); dut->io_in_23 = inputs[23];
    inputs[24] = rand(); dut->io_in_24 = inputs[24];
    inputs[25] = rand(); dut->io_in_25 = inputs[25];
    inputs[26] = rand(); dut->io_in_26 = inputs[26];
    inputs[27] = rand(); dut->io_in_27 = inputs[27];
    inputs[28] = rand(); dut->io_in_28 = inputs[28];
    inputs[29] = rand(); dut->io_in_29 = inputs[29];
    inputs[30] = rand(); dut->io_in_30 = inputs[30];
    inputs[31] = rand(); dut->io_in_31 = inputs[31];

    // Compute expected bucket counts
    for (int i = 0; i < 32; i++) {
        uint32_t bucket = (inputs[i] >> shift) & mask;
        expected[bucket]++;
    }

    result.push(expected);

    // Check outputs when valid (2-cycle pipeline latency)
    if (dut->io_outValid) {
        auto r = result.front();
        result.pop();
        if (
            dut->io_out_0  != r[0]  ||
            dut->io_out_1  != r[1]  ||
            dut->io_out_2  != r[2]  ||
            dut->io_out_3  != r[3]  ||
            dut->io_out_4  != r[4]  ||
            dut->io_out_5  != r[5]  ||
            dut->io_out_6  != r[6]  ||
            dut->io_out_7  != r[7]  ||
            dut->io_out_8  != r[8]  ||
            dut->io_out_9  != r[9]  ||
            dut->io_out_10 != r[10] ||
            dut->io_out_11 != r[11] ||
            dut->io_out_12 != r[12] ||
            dut->io_out_13 != r[13] ||
            dut->io_out_14 != r[14] ||
            dut->io_out_15 != r[15] ||
            dut->io_out_16 != r[16] ||
            dut->io_out_17 != r[17] ||
            dut->io_out_18 != r[18] ||
            dut->io_out_19 != r[19] ||
            dut->io_out_20 != r[20] ||
            dut->io_out_21 != r[21] ||
            dut->io_out_22 != r[22] ||
            dut->io_out_23 != r[23] ||
            dut->io_out_24 != r[24] ||
            dut->io_out_25 != r[25] ||
            dut->io_out_26 != r[26] ||
            dut->io_out_27 != r[27] ||
            dut->io_out_28 != r[28] ||
            dut->io_out_29 != r[29] ||
            dut->io_out_30 != r[30] ||
            dut->io_out_31 != r[31] ||
            dut->io_out_32 != r[32] ||
            dut->io_out_33 != r[33] ||
            dut->io_out_34 != r[34] ||
            dut->io_out_35 != r[35] ||
            dut->io_out_36 != r[36] ||
            dut->io_out_37 != r[37] ||
            dut->io_out_38 != r[38] ||
            dut->io_out_39 != r[39] ||
            dut->io_out_40 != r[40] ||
            dut->io_out_41 != r[41] ||
            dut->io_out_42 != r[42] ||
            dut->io_out_43 != r[43] ||
            dut->io_out_44 != r[44] ||
            dut->io_out_45 != r[45] ||
            dut->io_out_46 != r[46] ||
            dut->io_out_47 != r[47] ||
            dut->io_out_48 != r[48] ||
            dut->io_out_49 != r[49] ||
            dut->io_out_50 != r[50] ||
            dut->io_out_51 != r[51] ||
            dut->io_out_52 != r[52] ||
            dut->io_out_53 != r[53] ||
            dut->io_out_54 != r[54] ||
            dut->io_out_55 != r[55] ||
            dut->io_out_56 != r[56] ||
            dut->io_out_57 != r[57] ||
            dut->io_out_58 != r[58] ||
            dut->io_out_59 != r[59] ||
            dut->io_out_60 != r[60] ||
            dut->io_out_61 != r[61] ||
            dut->io_out_62 != r[62] ||
            dut->io_out_63 != r[63]
        ) {
            printf("\033[41;32mVerilator: Histogram Test FAILED!\033[0m\n");
            stopFlag = 2;
        }
    }
}
int main(int argc, char **argv)
{
    contextp = new VerilatedContext;
    contextp->commandArgs(argc, argv);
    dut = new VHistogram;
    Verilated::traceEverOn(true);
    VerilatedFstC *m_trace = new VerilatedFstC;
    dut->trace(m_trace, 99);
    m_trace->open("wave/Histogram.fst");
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
        printf("\033[42;32mVerilator: Histogram Test PASS!\033[0m\n");
    } else {
        printf("\033[41;32mVerilator: Histogram Test FAILED!\033[0m\n");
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
