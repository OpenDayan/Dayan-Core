#include <stdlib.h>
#include <iostream>
#include <verilated.h>
#include "verilated_fst_c.h"
#include "VPrefixALU.h"
#include <vector>
#include <queue>
#define MAX_SIM_TIME 1000
VerilatedContext *contextp;
VPrefixALU *dut;
unsigned long long sim_time = 0;
unsigned int stopFlag = 0;
#define TEST_MASK 0xFF;

static inline void mainLoop()
{
    static std::queue<std::array<uint32_t, 33>> result;
    std::array<uint32_t, 33> arr;
    dut->io_opIn_valid = 1;
    dut->io_opIn_bits  = 0;
    dut->io_in_0  = rand() & TEST_MASK;
    dut->io_in_1  = rand() & TEST_MASK;
    dut->io_in_2  = rand() & TEST_MASK;
    dut->io_in_3  = rand() & TEST_MASK;
    dut->io_in_4  = rand() & TEST_MASK;
    dut->io_in_5  = rand() & TEST_MASK;
    dut->io_in_6  = rand() & TEST_MASK;
    dut->io_in_7  = rand() & TEST_MASK;
    dut->io_in_8  = rand() & TEST_MASK;
    dut->io_in_9  = rand() & TEST_MASK;
    dut->io_in_10 = rand() & TEST_MASK;
    dut->io_in_11 = rand() & TEST_MASK;
    dut->io_in_12 = rand() & TEST_MASK;
    dut->io_in_13 = rand() & TEST_MASK;
    dut->io_in_14 = rand() & TEST_MASK;
    dut->io_in_15 = rand() & TEST_MASK;
    dut->io_in_16 = rand() & TEST_MASK;
    dut->io_in_17 = rand() & TEST_MASK;
    dut->io_in_18 = rand() & TEST_MASK;
    dut->io_in_19 = rand() & TEST_MASK;
    dut->io_in_20 = rand() & TEST_MASK;
    dut->io_in_21 = rand() & TEST_MASK;
    dut->io_in_22 = rand() & TEST_MASK;
    dut->io_in_23 = rand() & TEST_MASK;
    dut->io_in_24 = rand() & TEST_MASK;
    dut->io_in_25 = rand() & TEST_MASK;
    dut->io_in_26 = rand() & TEST_MASK;
    dut->io_in_27 = rand() & TEST_MASK;
    dut->io_in_28 = rand() & TEST_MASK;
    dut->io_in_29 = rand() & TEST_MASK;
    dut->io_in_30 = rand() & TEST_MASK;
    dut->io_in_31 = rand() & TEST_MASK;
    dut->io_in_32 = rand() & TEST_MASK;
    arr[0] = dut->io_in_0;
    arr[1] = arr[0] + dut->io_in_1;
    arr[2] = arr[1] + dut->io_in_2;
    arr[3] = arr[2] + dut->io_in_3;
    arr[4] = arr[3] + dut->io_in_4;
    arr[5] = arr[4] + dut->io_in_5;
    arr[6] = arr[5] + dut->io_in_6;
    arr[7] = arr[6] + dut->io_in_7;
    arr[8] = arr[7] + dut->io_in_8;
    arr[9] = arr[8] + dut->io_in_9;
    arr[10] = arr[9] + dut->io_in_10;
    arr[11] = arr[10] + dut->io_in_11;
    arr[12] = arr[11] + dut->io_in_12;
    arr[13] = arr[12] + dut->io_in_13;
    arr[14] = arr[13] + dut->io_in_14;
    arr[15] = arr[14] + dut->io_in_15;
    arr[16] = arr[15] + dut->io_in_16;
    arr[17] = arr[16] + dut->io_in_17;
    arr[18] = arr[17] + dut->io_in_18;
    arr[19] = arr[18] + dut->io_in_19;
    arr[20] = arr[19] + dut->io_in_20;
    arr[21] = arr[20] + dut->io_in_21;
    arr[22] = arr[21] + dut->io_in_22;
    arr[23] = arr[22] + dut->io_in_23;
    arr[24] = arr[23] + dut->io_in_24;
    arr[25] = arr[24] + dut->io_in_25;
    arr[26] = arr[25] + dut->io_in_26;
    arr[27] = arr[26] + dut->io_in_27;
    arr[28] = arr[27] + dut->io_in_28;
    arr[29] = arr[28] + dut->io_in_29;
    arr[30] = arr[29] + dut->io_in_30;
    arr[31] = arr[30] + dut->io_in_31;
    arr[32] = arr[31] + dut->io_in_32;
    result.push(arr);
    if(dut->io_opOut_valid) {
        auto r = result.front();
        result.pop();
        if(
            dut->io_out_0 != r[0] ||
            dut->io_out_1 != r[1] ||
            dut->io_out_2 != r[2] ||
            dut->io_out_3 != r[3] ||
            dut->io_out_4 != r[4] ||
            dut->io_out_5 != r[5] ||
            dut->io_out_6 != r[6] ||
            dut->io_out_7 != r[7] ||
            dut->io_out_8 != r[8] ||
            dut->io_out_9 != r[9] ||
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
            dut->io_out_32 != r[32]
        ) {
            printf("\033[41;32mVerilator: PrefixALU Test FAILED!\033[0m\n");
            stopFlag = 2;
        }
    }
}
int main(int argc, char **argv)
{
    contextp = new VerilatedContext;
    contextp->commandArgs(argc, argv);
    dut = new VPrefixALU;
    Verilated::traceEverOn(true);
    VerilatedFstC *m_trace = new VerilatedFstC;
    dut->trace(m_trace, 99);
    m_trace->open("wave/PrefixALU.fst");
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
        printf("\033[42;32mVerilator: PrefixALU Test PASS!\033[0m\n");
    } else {
        printf("\033[41;32mVerilator: PrefixALU Test FAILED!\033[0m\n");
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
