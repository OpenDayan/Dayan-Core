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
    static std::queue<std::array<int, 8>> result;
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
        if(dut->io_outValid) {
            dut->io_b_0 = dut->io_c_0;
            dut->io_b_1 = dut->io_c_1;
            dut->io_b_2 = dut->io_c_2;
            dut->io_b_3 = dut->io_c_3;
            dut->io_b_4 = dut->io_c_4;
            dut->io_b_5 = dut->io_c_5;
            dut->io_b_6 = dut->io_c_6;
            dut->io_b_7 = dut->io_c_7;
        } else {
            dut->io_b_0 = 0;
            dut->io_b_1 = 0;
            dut->io_b_2 = 0;
            dut->io_b_3 = 0;
            dut->io_b_4 = 0;
            dut->io_b_5 = 0;
            dut->io_b_6 = 0;
            dut->io_b_7 = 0;
        }
    }
    if(dut->io_reduce) {
        std::array<int, 8> arr = {
            dut->io_a_0 + dut->io_a_1,
            dut->io_a_2 + dut->io_a_3,
            dut->io_a_4 + dut->io_a_5,
            dut->io_a_6 + dut->io_a_7,
            dut->io_b_0 + dut->io_b_1,
            dut->io_b_2 + dut->io_b_3,
            dut->io_b_4 + dut->io_b_5,
            dut->io_b_6 + dut->io_b_7
        };
        result.push(arr);
    } else {
        std::array<int, 8> arr = {
            dut->io_a_0 + dut->io_b_0,
            dut->io_a_1 + dut->io_b_1,
            dut->io_a_2 + dut->io_b_2,
            dut->io_a_3 + dut->io_b_3,
            dut->io_a_4 + dut->io_b_4,
            dut->io_a_5 + dut->io_b_5,
            dut->io_a_6 + dut->io_b_6,
            dut->io_a_7 + dut->io_b_7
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
