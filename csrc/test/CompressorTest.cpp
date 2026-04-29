#include <stdlib.h>
#include <iostream>
#include <verilated.h>
#include "verilated_fst_c.h"
#include "VCompressor.h"
#include <vector>
#include <queue>
#include <array>
#include <cstring>
#define MAX_SIM_TIME 1000
VerilatedContext *contextp;
VCompressor *dut;
unsigned long long sim_time = 0;
unsigned int stopFlag = 0;

static inline void mainLoop()
{
    static std::queue<std::array<uint32_t, 64>> result;
    static std::queue<uint32_t> countResult;
    std::array<uint32_t, 64> expected;
    expected.fill(0);

    uint32_t inputs[32];
    uint8_t  masks[32];
    uint32_t inInit = rand() % 33; // keep inInit + popcount(mask) <= 64

    dut->io_inValid = 1;
    dut->io_inInit  = inInit;

    // Generate random mask and data; masked-out lanes get data=0
    uint32_t maskVal = rand();
    for (int i = 0; i < 32; i++) {
        masks[i] = (maskVal >> i) & 1;
        if (masks[i]) {
            inputs[i] = rand();
        } else {
            inputs[i] = 0;
        }
    }

    // Drive mask inputs
    dut->io_inMask_0  = masks[0];
    dut->io_inMask_1  = masks[1];
    dut->io_inMask_2  = masks[2];
    dut->io_inMask_3  = masks[3];
    dut->io_inMask_4  = masks[4];
    dut->io_inMask_5  = masks[5];
    dut->io_inMask_6  = masks[6];
    dut->io_inMask_7  = masks[7];
    dut->io_inMask_8  = masks[8];
    dut->io_inMask_9  = masks[9];
    dut->io_inMask_10 = masks[10];
    dut->io_inMask_11 = masks[11];
    dut->io_inMask_12 = masks[12];
    dut->io_inMask_13 = masks[13];
    dut->io_inMask_14 = masks[14];
    dut->io_inMask_15 = masks[15];
    dut->io_inMask_16 = masks[16];
    dut->io_inMask_17 = masks[17];
    dut->io_inMask_18 = masks[18];
    dut->io_inMask_19 = masks[19];
    dut->io_inMask_20 = masks[20];
    dut->io_inMask_21 = masks[21];
    dut->io_inMask_22 = masks[22];
    dut->io_inMask_23 = masks[23];
    dut->io_inMask_24 = masks[24];
    dut->io_inMask_25 = masks[25];
    dut->io_inMask_26 = masks[26];
    dut->io_inMask_27 = masks[27];
    dut->io_inMask_28 = masks[28];
    dut->io_inMask_29 = masks[29];
    dut->io_inMask_30 = masks[30];
    dut->io_inMask_31 = masks[31];

    // Drive data inputs
    dut->io_in_0  = inputs[0];
    dut->io_in_1  = inputs[1];
    dut->io_in_2  = inputs[2];
    dut->io_in_3  = inputs[3];
    dut->io_in_4  = inputs[4];
    dut->io_in_5  = inputs[5];
    dut->io_in_6  = inputs[6];
    dut->io_in_7  = inputs[7];
    dut->io_in_8  = inputs[8];
    dut->io_in_9  = inputs[9];
    dut->io_in_10 = inputs[10];
    dut->io_in_11 = inputs[11];
    dut->io_in_12 = inputs[12];
    dut->io_in_13 = inputs[13];
    dut->io_in_14 = inputs[14];
    dut->io_in_15 = inputs[15];
    dut->io_in_16 = inputs[16];
    dut->io_in_17 = inputs[17];
    dut->io_in_18 = inputs[18];
    dut->io_in_19 = inputs[19];
    dut->io_in_20 = inputs[20];
    dut->io_in_21 = inputs[21];
    dut->io_in_22 = inputs[22];
    dut->io_in_23 = inputs[23];
    dut->io_in_24 = inputs[24];
    dut->io_in_25 = inputs[25];
    dut->io_in_26 = inputs[26];
    dut->io_in_27 = inputs[27];
    dut->io_in_28 = inputs[28];
    dut->io_in_29 = inputs[29];
    dut->io_in_30 = inputs[30];
    dut->io_in_31 = inputs[31];

    // Compute expected output
    // The Compressor compacts valid (masked-in) lanes into contiguous output positions.
    // For each lane i where masks[i]==1, its data should appear at the output position
    // equal to inInit + (number of set bits in masks[0..i-1]).
    uint32_t pos = inInit;
    for (int i = 0; i < 32; i++) {
        if (masks[i]) {
            expected[pos] = inputs[i];
            pos++;
        }
    }
    uint32_t expectedCount = pos;

    result.push(expected);
    countResult.push(expectedCount);

    // Check outputs when valid (3-cycle pipeline latency)
    if (dut->io_outValid) {
        auto r  = result.front();
        result.pop();
        auto rc = countResult.front();
        countResult.pop();
        if (
            dut->io_outValidCount != rc ||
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
            printf("\033[41;32mVerilator: Compressor Test FAILED!\033[0m\n");
            stopFlag = 2;
        }
    }
}
int main(int argc, char **argv)
{
    contextp = new VerilatedContext;
    contextp->commandArgs(argc, argv);
    dut = new VCompressor;
    Verilated::traceEverOn(true);
    VerilatedFstC *m_trace = new VerilatedFstC;
    dut->trace(m_trace, 99);
    m_trace->open("wave/Compressor.fst");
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
        printf("\033[42;32mVerilator: Compressor Test PASS!\033[0m\n");
    } else {
        printf("\033[41;32mVerilator: Compressor Test FAILED!\033[0m\n");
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
