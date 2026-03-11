#include <stdlib.h>
#include <iostream>
#include <verilated.h>
#include "verilated_fst_c.h"
#include "VElemReduceArray.h"
#include <array>
#include <queue>
#define MAX_SIM_TIME 1000
VerilatedContext *contextp;
VElemReduceArray *dut;
unsigned long long sim_time = 0;
unsigned int stopFlag = 0;

#define CHECK_MISMATCH(i) \
    if (dut->io_c_ ## i != r[i]) \
        printf("MISSMATCH " #i ": %d != %d\n", dut->io_c_ ## i, r[i])

static inline void mainLoop()
{
    static std::queue<std::array<int, 32>> result;
    dut->io_stall = 0;
    dut->io_inValid = 1;
    dut->io_inOp = 0;
    if(0) {
        // RANDOM DEMO
        dut->io_reduce = rand() & 1;
        dut->io_a_0 = rand() % 20;dut->io_b_0 = rand() % 20;
        dut->io_a_1 = rand() % 20;dut->io_b_1 = rand() % 20;
        dut->io_a_2 = rand() % 20;dut->io_b_2 = rand() % 20;
        dut->io_a_3 = rand() % 20;dut->io_b_3 = rand() % 20;
        dut->io_a_4 = rand() % 20;dut->io_b_4 = rand() % 20;
        dut->io_a_5 = rand() % 20;dut->io_b_5 = rand() % 20;
        dut->io_a_6 = rand() % 20;dut->io_b_6 = rand() % 20;
        dut->io_a_7 = rand() % 20;dut->io_b_7 = rand() % 20;
        dut->io_a_8 = rand() % 20;dut->io_b_8 = rand() % 20;
        dut->io_a_9 = rand() % 20;dut->io_b_9 = rand() % 20;
        dut->io_a_10 = rand() % 20;dut->io_b_10 = rand() % 20;
        dut->io_a_11 = rand() % 20;dut->io_b_11 = rand() % 20;
        dut->io_a_12 = rand() % 20;dut->io_b_12 = rand() % 20;
        dut->io_a_13 = rand() % 20;dut->io_b_13 = rand() % 20;
        dut->io_a_14 = rand() % 20;dut->io_b_14 = rand() % 20;
        dut->io_a_15 = rand() % 20;dut->io_b_15 = rand() % 20;
        dut->io_a_16 = rand() % 20;dut->io_b_16 = rand() % 20;
        dut->io_a_17 = rand() % 20;dut->io_b_17 = rand() % 20;
        dut->io_a_18 = rand() % 20;dut->io_b_18 = rand() % 20;
        dut->io_a_19 = rand() % 20;dut->io_b_19 = rand() % 20;
        dut->io_a_20 = rand() % 20;dut->io_b_20 = rand() % 20;
        dut->io_a_21 = rand() % 20;dut->io_b_21 = rand() % 20;
        dut->io_a_22 = rand() % 20;dut->io_b_22 = rand() % 20;
        dut->io_a_23 = rand() % 20;dut->io_b_23 = rand() % 20;
        dut->io_a_24 = rand() % 20;dut->io_b_24 = rand() % 20;
        dut->io_a_25 = rand() % 20;dut->io_b_25 = rand() % 20;
        dut->io_a_26 = rand() % 20;dut->io_b_26 = rand() % 20;
        dut->io_a_27 = rand() % 20;dut->io_b_27 = rand() % 20;
        dut->io_a_28 = rand() % 20;dut->io_b_28 = rand() % 20;
        dut->io_a_29 = rand() % 20;dut->io_b_29 = rand() % 20;
        dut->io_a_30 = rand() % 20;dut->io_b_30 = rand() % 20;
        dut->io_a_31 = rand() % 20;dut->io_b_31 = rand() % 20;
    }
    if(1) {
        // ACC Demo
        dut->io_reduce = 1;
        dut->io_a_0 = 1;
        dut->io_a_1 = 2;
        dut->io_a_2 = 4;
        dut->io_a_3 = 8;
        dut->io_a_4 = 16;
        dut->io_a_5 = 32;
        dut->io_a_6 = 64;
        dut->io_a_7 = 128;
        dut->io_a_8 = 256;
        dut->io_a_9 = 512;
        dut->io_a_10 = 1024;
        dut->io_a_11 = 2048;
        dut->io_a_12 = 4096;
        dut->io_a_13 = 8192;
        dut->io_a_14 = 16384;
        dut->io_a_15 = 32768;
        dut->io_a_16 = 1;
        dut->io_a_17 = 2;
        dut->io_a_18 = 4;
        dut->io_a_19 = 8;
        dut->io_a_20 = 16;
        dut->io_a_21 = 32;
        dut->io_a_22 = 64;
        dut->io_a_23 = 128;
        dut->io_a_24 = 256;
        dut->io_a_25 = 512;
        dut->io_a_26 = 1024;
        dut->io_a_27 = 2048;
        dut->io_a_28 = 4096;
        dut->io_a_29 = 8192;
        dut->io_a_30 = 16384;
        dut->io_a_31 = 32768;
        if(dut->io_outValid) {
            dut->io_b_0 = dut->io_c_0;
            dut->io_b_1 = dut->io_c_1;
            dut->io_b_2 = dut->io_c_2;
            dut->io_b_3 = dut->io_c_3;
            dut->io_b_4 = dut->io_c_4;
            dut->io_b_5 = dut->io_c_5;
            dut->io_b_6 = dut->io_c_6;
            dut->io_b_7 = dut->io_c_7;
            dut->io_b_8 = dut->io_c_8;
            dut->io_b_9 = dut->io_c_9;
            dut->io_b_10 = dut->io_c_10;
            dut->io_b_11 = dut->io_c_11;
            dut->io_b_12 = dut->io_c_12;
            dut->io_b_13 = dut->io_c_13;
            dut->io_b_14 = dut->io_c_14;
            dut->io_b_15 = dut->io_c_15;
            dut->io_b_16 = dut->io_c_16;
            dut->io_b_17 = dut->io_c_17;
            dut->io_b_18 = dut->io_c_18;
            dut->io_b_19 = dut->io_c_19;
            dut->io_b_20 = dut->io_c_20;
            dut->io_b_21 = dut->io_c_21;
            dut->io_b_22 = dut->io_c_22;
            dut->io_b_23 = dut->io_c_23;
            dut->io_b_24 = dut->io_c_24;
            dut->io_b_25 = dut->io_c_25;
            dut->io_b_26 = dut->io_c_26;
            dut->io_b_27 = dut->io_c_27;
            dut->io_b_28 = dut->io_c_28;
            dut->io_b_29 = dut->io_c_29;
            dut->io_b_30 = dut->io_c_30;
            dut->io_b_31 = dut->io_c_31;
        } else {
            dut->io_b_0 = 0;
            dut->io_b_1 = 0;
            dut->io_b_2 = 0;
            dut->io_b_3 = 0;
            dut->io_b_4 = 0;
            dut->io_b_5 = 0;
            dut->io_b_6 = 0;
            dut->io_b_7 = 0;
            dut->io_b_8 = 0;
            dut->io_b_9 = 0;
            dut->io_b_10 = 0;
            dut->io_b_11 = 0;
            dut->io_b_12 = 0;
            dut->io_b_13 = 0;
            dut->io_b_14 = 0;
            dut->io_b_15 = 0;
            dut->io_b_16 = 0;
            dut->io_b_17 = 0;
            dut->io_b_18 = 0;
            dut->io_b_19 = 0;
            dut->io_b_20 = 0;
            dut->io_b_21 = 0;
            dut->io_b_22 = 0;
            dut->io_b_23 = 0;
            dut->io_b_24 = 0;
            dut->io_b_25 = 0;
            dut->io_b_26 = 0;
            dut->io_b_27 = 0;
            dut->io_b_28 = 0;
            dut->io_b_29 = 0;
            dut->io_b_30 = 0;
            dut->io_b_31 = 0;
        }
    }
    if(dut->io_reduce) {
        std::array<int, 32> arr = {
            dut->io_a_0 + dut->io_a_1,
            dut->io_a_2 + dut->io_a_3,
            dut->io_a_4 + dut->io_a_5,
            dut->io_a_6 + dut->io_a_7,
            dut->io_a_8 + dut->io_a_9,
            dut->io_a_10 + dut->io_a_11,
            dut->io_a_12 + dut->io_a_13,
            dut->io_a_14 + dut->io_a_15,
            dut->io_a_16 + dut->io_a_17,
            dut->io_a_18 + dut->io_a_19,
            dut->io_a_20 + dut->io_a_21,
            dut->io_a_22 + dut->io_a_23,
            dut->io_a_24 + dut->io_a_25,
            dut->io_a_26 + dut->io_a_27,
            dut->io_a_28 + dut->io_a_29,
            dut->io_a_30 + dut->io_a_31,
            dut->io_b_0 + dut->io_b_1,
            dut->io_b_2 + dut->io_b_3,
            dut->io_b_4 + dut->io_b_5,
            dut->io_b_6 + dut->io_b_7,
            dut->io_b_8 + dut->io_b_9,
            dut->io_b_10 + dut->io_b_11,
            dut->io_b_12 + dut->io_b_13,
            dut->io_b_14 + dut->io_b_15,
            dut->io_b_16 + dut->io_b_17,
            dut->io_b_18 + dut->io_b_19,
            dut->io_b_20 + dut->io_b_21,
            dut->io_b_22 + dut->io_b_23,
            dut->io_b_24 + dut->io_b_25,
            dut->io_b_26 + dut->io_b_27,
            dut->io_b_28 + dut->io_b_29,
            dut->io_b_30 + dut->io_b_31
        };
        result.push(arr);
    } else {
        std::array<int, 32> arr = {
            dut->io_a_0 + dut->io_b_0,
            dut->io_a_1 + dut->io_b_1,
            dut->io_a_2 + dut->io_b_2,
            dut->io_a_3 + dut->io_b_3,
            dut->io_a_4 + dut->io_b_4,
            dut->io_a_5 + dut->io_b_5,
            dut->io_a_6 + dut->io_b_6,
            dut->io_a_7 + dut->io_b_7,
            dut->io_a_8 + dut->io_b_8,
            dut->io_a_9 + dut->io_b_9,
            dut->io_a_10 + dut->io_b_10,
            dut->io_a_11 + dut->io_b_11,
            dut->io_a_12 + dut->io_b_12,
            dut->io_a_13 + dut->io_b_13,
            dut->io_a_14 + dut->io_b_14,
            dut->io_a_15 + dut->io_b_15,
            dut->io_a_16 + dut->io_b_16,
            dut->io_a_17 + dut->io_b_17,
            dut->io_a_18 + dut->io_b_18,
            dut->io_a_19 + dut->io_b_19,
            dut->io_a_20 + dut->io_b_20,
            dut->io_a_21 + dut->io_b_21,
            dut->io_a_22 + dut->io_b_22,
            dut->io_a_23 + dut->io_b_23,
            dut->io_a_24 + dut->io_b_24,
            dut->io_a_25 + dut->io_b_25,
            dut->io_a_26 + dut->io_b_26,
            dut->io_a_27 + dut->io_b_27,
            dut->io_a_28 + dut->io_b_28,
            dut->io_a_29 + dut->io_b_29,
            dut->io_a_30 + dut->io_b_30,
            dut->io_a_31 + dut->io_b_31
        };
        result.push(arr);
    }
    if(dut->io_outValid) {
        auto r = result.front();
        result.pop();
        CHECK_MISMATCH(0);
        CHECK_MISMATCH(1);
        CHECK_MISMATCH(2);
        CHECK_MISMATCH(3);
        CHECK_MISMATCH(4);
        CHECK_MISMATCH(5);
        CHECK_MISMATCH(6);
        CHECK_MISMATCH(7);
        CHECK_MISMATCH(8);
        CHECK_MISMATCH(9);
        CHECK_MISMATCH(10);
        CHECK_MISMATCH(11);
        CHECK_MISMATCH(12);
        CHECK_MISMATCH(13);
        CHECK_MISMATCH(14);
        CHECK_MISMATCH(15);
        CHECK_MISMATCH(16);
        CHECK_MISMATCH(17);
        CHECK_MISMATCH(18);
        CHECK_MISMATCH(19);
        CHECK_MISMATCH(20);
        CHECK_MISMATCH(21);
        CHECK_MISMATCH(22);
        CHECK_MISMATCH(23);
        CHECK_MISMATCH(24);
        CHECK_MISMATCH(25);
        CHECK_MISMATCH(26);
        CHECK_MISMATCH(27);
        CHECK_MISMATCH(28);
        CHECK_MISMATCH(29);
        CHECK_MISMATCH(30);
        CHECK_MISMATCH(31);
    }
}
int main(int argc, char **argv)
{
    contextp = new VerilatedContext;
    contextp->commandArgs(argc, argv);
    dut = new VElemReduceArray;
    Verilated::traceEverOn(true);
    VerilatedFstC *m_trace = new VerilatedFstC;
    dut->trace(m_trace, 99);
    m_trace->open("wave/ElemReduceArray.fst");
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
        printf("\033[42;32mVerilator: ElemReduceArray Test PASS!\033[0m\n");
    } else {
        printf("\033[41;32mVerilator: ElemReduceArray Test FAILED!\033[0m\n");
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
