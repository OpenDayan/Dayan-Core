#include <stdlib.h>
#include <iostream>
#include <verilated.h>
#include "verilated_fst_c.h"
#include "VLoopGeneratorHarness.h"
#include <vector>
#include <array>
#include <queue>
#define MAX_SIM_TIME 1000
VerilatedContext *contextp;
VLoopGeneratorHarness *dut;
unsigned long long sim_time = 0;
unsigned int stopFlag = 0;

std::queue<std::array<unsigned int, 4>> expected;

static int DIM0 = 5, DIM1 = 0, DIM2 = 4, DIM3 = 3, INIT0 = 233, INIT1 = 455,
stride0_0 = 5, stride0_1 = 7, stride0_2 =  9, stride0_3 = 11,
stride1_0 = 6, stride1_1 = 8, stride1_2 = 10, stride1_3 = 12;

static inline void mainLoop()
{
    if(!sim_time) {
        for(int dim3 = 0; dim3 <= DIM3; dim3++) {
            for(int dim2 = 0; dim2 <= DIM2; dim2++) {
                for(int dim1 = 0; dim1 <= DIM1; dim1++) {
                    for(int dim0 = 0; dim0 <= DIM0; dim0++) {
                        expected.push({dim0, dim1, dim2, dim3});
                    }
                }
            }
        }
        dut->io_inFire = 1;
        dut->io_dims_0 = DIM0;
        dut->io_dims_1 = DIM1;
        dut->io_dims_2 = DIM2;
        dut->io_dims_3 = DIM3;
        dut->io_outFire = 0;
        dut->io_inits_0 = INIT0;
        dut->io_inits_1 = INIT1;
        dut->io_strides_0_0 = stride0_0;
        dut->io_strides_0_1 = stride0_1;
        dut->io_strides_0_2 = stride0_2;
        dut->io_strides_0_3 = stride0_3;
        dut->io_strides_1_0 = stride1_0;
        dut->io_strides_1_1 = stride1_1;
        dut->io_strides_1_2 = stride1_2;
        dut->io_strides_1_3 = stride1_3;
    } else {
        dut->io_inFire = 0;
        if(expected.size() == 1) {
            if(!dut->io_last) {
                printf("\033[41;32mError: Expected last signal to be high when the last iteration is reached.\033[0m\n");
                stopFlag = 2;
                return;
            }
        }
        // Check Result
        auto top = expected.front();
        if(dut->io_curDims_0 != top[0] ||
           dut->io_curDims_1 != top[1] ||
           dut->io_curDims_2 != top[2] ||
           dut->io_curDims_3 != top[3]
        ) {
            printf("\033[41;32mError: Expected current dimensions to be [%u, %u, %u, %u], but got [%u, %u, %u, %u].\033[0m\n",
                   top[0], top[1], top[2], top[3],
                   dut->io_curDims_0, dut->io_curDims_1, dut->io_curDims_2, dut->io_curDims_3
            );
            stopFlag = 2;
        }
        auto iter0 = INIT0 + top[0] * stride0_0 + top[1] * stride0_1 + top[2] * stride0_2 + top[3] * stride0_3;
        auto iter1 = INIT1 + top[0] * stride1_0 + top[1] * stride1_1 + top[2] * stride1_2 + top[3] * stride1_3;
        if(dut->io_iters_0 != iter0 ||
           dut->io_iters_1 != iter1
        ) {
            printf("\033[41;32mError: Expected iteration counts to be [%u, %u], but got [%u, %u].\033[0m\n",
                   iter0, iter1,
                   dut->io_iters_0, dut->io_iters_1
            );
            stopFlag = 2;
        }
        dut->io_outFire = (sim_time % 3) == 1;
        if(dut->io_outFire) {
            expected.pop();
            if(expected.empty()) {
                printf("\033[42;32mAll iterations passed!\033[0m\n");
                stopFlag = 1;
                return;
            }
        }
    }
}
int main(int argc, char **argv)
{
    contextp = new VerilatedContext;
    contextp->commandArgs(argc, argv);
    dut = new VLoopGeneratorHarness;
    Verilated::traceEverOn(true);
    VerilatedFstC *m_trace = new VerilatedFstC;
    dut->trace(m_trace, 99);
    m_trace->open("wave/LoopGeneratorHarness.fst");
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
            if((--stopFlag) <= 1) break;
        }
    }
    if(!stopFlag) {
        printf("\033[42;32mVerilator: LoopGeneratorHarness Test PASS!\033[0m\n");
    } else {
        printf("\033[41;32mVerilator: LoopGeneratorHarness Test FAILED!\033[0m\n");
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
