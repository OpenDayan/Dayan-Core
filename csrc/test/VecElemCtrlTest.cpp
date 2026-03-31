#include <stdlib.h>
#include <iostream>
#include <verilated.h>
#include "verilated_fst_c.h"
#include "VVecElemCtrl.h"
#include <vector>
#include <queue>
#define MAX_SIM_TIME 1000
VerilatedContext *contextp;
VVecElemCtrl *dut;
unsigned long long sim_time = 0;
unsigned int stopFlag = 0;

static inline void mainLoop()
{
    dut->io_cmdIn_valid = sim_time == 0;
    dut->io_cmdIn_bits_is_elemwise = 1;
    dut->io_cmdIn_bits_is_sfu = 0;
    dut->io_cmdIn_bits_is_convert = 0;
    dut->io_cmdIn_bits_is_broadcast = 0;
    dut->io_cmdIn_bits_op = 0x0;    // Add
    dut->io_cmdIn_bits_dt = 0x0;
    dut->io_cmdIn_bits_rm = 0x0;
    dut->io_cmdIn_bits_baseA = 0xA0000;
    dut->io_cmdIn_bits_baseB = 0xB0000;
    dut->io_cmdIn_bits_baseC = 0xC0000;
    dut->io_cmdIn_bits_csr_Dim0 = 34; // 35 Entry Reduce
    dut->io_cmdIn_bits_csr_Dim1 = 9;  //  9 Reduce Request to finish
    dut->io_cmdIn_bits_csr_Dim2 = 0;
    dut->io_cmdIn_bits_csr_Dim3 = 0;
    dut->io_cmdIn_bits_csr_Src0Dim1Stride = 34 * 4;
    dut->io_cmdIn_bits_csr_Src1Dim1Stride = 0x4;
    dut->io_cmdIn_bits_csr_DstDim1Stride = 0x4;
    dut->io_cmdOut_ready = 1;
}
int main(int argc, char **argv)
{
    contextp = new VerilatedContext;
    contextp->commandArgs(argc, argv);
    dut = new VVecElemCtrl;
    Verilated::traceEverOn(true);
    VerilatedFstC *m_trace = new VerilatedFstC;
    dut->trace(m_trace, 99);
    m_trace->open("wave/VecElemCtrl.fst");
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
        printf("\033[42;32mVerilator: VecElemCtrl Test PASS!\033[0m\n");
    } else {
        printf("\033[41;32mVerilator: VecElemCtrl Test FAILED!\033[0m\n");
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
