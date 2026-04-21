#include <stdlib.h>
#include <iostream>
#include <verilated.h>
#include "verilated_fst_c.h"
#include "VBenesNet.h"
#include <vector>
#include <queue>
#define MAX_SIM_TIME 1000
VerilatedContext *contextp;
VBenesNet *dut;
unsigned long long sim_time = 0;
unsigned int stopFlag = 0;

static inline void mainLoop()
{
    dut->io_inValid = 1;
    dut->io_in_0  =  0;
    dut->io_in_1  =  1;
    dut->io_in_2  =  2;
    dut->io_in_3  =  3;
    dut->io_in_4  =  4;
    dut->io_in_5  =  5;
    dut->io_in_6  =  6;
    dut->io_in_7  =  7;
    dut->io_in_8  =  8;
    dut->io_in_9  =  9;
    dut->io_in_10 = 10;
    dut->io_in_11 = 11;
    dut->io_in_12 = 12;
    dut->io_in_13 = 13;
    dut->io_in_14 = 14;
    dut->io_in_15 = 15;
    dut->io_in_16 = 16;
    dut->io_in_17 = 17;
    dut->io_in_18 = 18;
    dut->io_in_19 = 19;
    dut->io_in_20 = 20;
    dut->io_in_21 = 21;
    dut->io_in_22 = 22;
    dut->io_in_23 = 23;
    dut->io_in_24 = 24;
    dut->io_in_25 = 25;
    dut->io_in_26 = 26;
    dut->io_in_27 = 27;
    dut->io_in_28 = 28;
    dut->io_in_29 = 29;
    dut->io_in_30 = 30;
    dut->io_in_31 = 31;
    dut->io_inControl.data()[0] = 0x801AF248;
    dut->io_inControl.data()[1] = 0x20006ACA;
    dut->io_inControl.data()[2] = 0x62622323;
    dut->io_inControl.data()[3] = 0xAFFB0B09;
    dut->io_inControl.data()[4] = 0x0000801E;
}
int main(int argc, char **argv)
{
    contextp = new VerilatedContext;
    contextp->commandArgs(argc, argv);
    dut = new VBenesNet;
    Verilated::traceEverOn(true);
    VerilatedFstC *m_trace = new VerilatedFstC;
    dut->trace(m_trace, 99);
    m_trace->open("wave/BenesNet.fst");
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
        printf("\033[42;32mVerilator: BenesNet Test PASS!\033[0m\n");
    } else {
        printf("\033[41;32mVerilator: BenesNet Test FAILED!\033[0m\n");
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
