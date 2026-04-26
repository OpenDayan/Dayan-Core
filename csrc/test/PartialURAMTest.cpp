#include <stdlib.h>
#include <iostream>
#include <verilated.h>
#include "verilated_fst_c.h"
#include "VPartialURAM.h"
#include <vector>
#include <queue>

#include "PartialURAM_Model.h"
#include "PartialURAM_Probes.h"

#define MAX_SIM_TIME 1000

VerilatedContext *contextp;
VPartialURAM *dut;
unsigned long long sim_time = 0;
unsigned int stopFlag = 0;

PartialURAM_Model g_model;

extern "C" long long UltraRamRead(int id, int raddr)
{
    return id | (raddr << 2);
}

extern "C" long long UltraRamWrite(int id, int byte_enable, int waddr, long long wdata)
{
    return 0;
}

static inline uint64_t aligned_addr(int portBytes)
{
    uint64_t maxAddr = PartialURAM_Model::URAM_SIZE - portBytes;
    uint64_t raw = rand() % maxAddr;
    return raw & ~(uint64_t)(portBytes - 1);
}

#define A_VALID(ch) dut->io_ifs_##ch##_a_valid
#define A_ID(ch)    dut->io_ifs_##ch##_a_bits_id
#define D_READY(ch) dut->io_ifs_##ch##_d_ready

#define P_VALID(ch, p) dut->io_ifs_##ch##_a_bits_port_##p##_valid
#define P_ADDR(ch, p)  dut->io_ifs_##ch##_a_bits_port_##p##_bits_address
#define P_BE(ch, p)    dut->io_ifs_##ch##_a_bits_port_##p##_bits_byteEnable
#define P_WEN(ch, p)   dut->io_ifs_##ch##_a_bits_port_##p##_bits_writeEnable

#define SET_RO_PORT(ch, p, bytes)               \
    do {                                        \
        P_VALID(ch, p) = 1;                     \
        P_ADDR(ch, p)  = aligned_addr(bytes);   \
        P_BE(ch, p)    = (bytes >= 32) ? 0xffffffffu : ((1u << bytes) - 1u); \
    } while (0)

#define SET_WO_PORT(ch, p, bytes)               \
    do {                                        \
        P_VALID(ch, p) = 1;                     \
        P_ADDR(ch, p)  = aligned_addr(bytes);   \
        P_BE(ch, p)    = (bytes >= 32) ? 0xffffffffu : ((1u << bytes) - 1u); \
    } while (0)

#define SET_RW_PORT(ch, p, bytes, wen)           \
    do {                                         \
        P_VALID(ch, p) = 1;                      \
        P_ADDR(ch, p)  = aligned_addr(bytes);    \
        P_BE(ch, p)    = (bytes >= 32) ? 0xffffffffu : ((1u << bytes) - 1u); \
        P_WEN(ch, p)   = wen;                    \
    } while (0)

static inline void clear_all_valid()
{
    A_VALID(0) = 0; A_VALID(1) = 0; A_VALID(2) = 0; A_VALID(3) = 0; A_VALID(4) = 0;
    A_VALID(5) = 0; A_VALID(6) = 0; A_VALID(7) = 0; A_VALID(8) = 0; A_VALID(9) = 0;
}

static inline void drive_ready()
{
    D_READY(0) = 1;
    D_READY(1) = 1;
    D_READY(2) = 1;
    D_READY(3) = 1;
    D_READY(4) = 1;
    D_READY(5) = 1;
    D_READY(6) = 1;
    D_READY(7) = 1;
    D_READY(8) = 1;
    D_READY(9) = 1;
}

static inline void drive_stimulus()
{
    clear_all_valid();
    drive_ready();

    if (sim_time >= 200) return;

    if ((rand() & 3) != 0) {
        A_VALID(0) = 1;
        A_ID(0) = rand() & 0xf;
        SET_RO_PORT(0,0,32); SET_RO_PORT(0,1,32);
        SET_RO_PORT(0,2,32); SET_RO_PORT(0,3,32);
        SET_RO_PORT(0,4,32); SET_RO_PORT(0,5,32);
        SET_RO_PORT(0,6,32); SET_RO_PORT(0,7,32);
    }

    if ((rand() & 3) != 0) {
        A_VALID(1) = 1;
        A_ID(1) = rand() & 0xf;
        SET_RO_PORT(1,0,32); SET_RO_PORT(1,1,32);
        SET_RO_PORT(1,2,32); SET_RO_PORT(1,3,32);
        SET_RO_PORT(1,4,32); SET_RO_PORT(1,5,32);
        SET_RO_PORT(1,6,32); SET_RO_PORT(1,7,32);
    }

    if ((rand() & 7) == 0) {
        A_VALID(2) = 1;
        A_ID(2) = rand() & 0xf;
        SET_WO_PORT(2,0,32);
    }

    if ((rand() & 7) == 0) {
        A_VALID(3) = 1;
        A_ID(3) = rand() & 0xf;
        SET_RO_PORT(3,0,32);
    }

    if ((rand() & 3) == 0) {
        A_VALID(4) = 1;
        A_ID(4) = rand() & 0xf;
        SET_RO_PORT(4,0,8); SET_RO_PORT(4,1,8);
        SET_RO_PORT(4,2,8); SET_RO_PORT(4,3,8);
        SET_RO_PORT(4,4,8); SET_RO_PORT(4,5,8);
        SET_RO_PORT(4,6,8); SET_RO_PORT(4,7,8);
    }

    if ((rand() & 3) == 0) {
        A_VALID(5) = 1;
        A_ID(5) = rand() & 0xf;
        SET_WO_PORT(5,0,8); SET_WO_PORT(5,1,8);
        SET_WO_PORT(5,2,8); SET_WO_PORT(5,3,8);
        SET_WO_PORT(5,4,8); SET_WO_PORT(5,5,8);
        SET_WO_PORT(5,6,8); SET_WO_PORT(5,7,8);
    }

    if ((rand() & 7) == 0) {
        A_VALID(6) = 1;
        A_ID(6) = rand() & 0xf;
        SET_RO_PORT(6,0,32);
    }

    if ((rand() & 7) == 0) {
        A_VALID(7) = 1;
        A_ID(7) = rand() & 0xf;
        SET_RO_PORT(7,0,32);
    }

    if ((rand() & 7) == 0) {
        A_VALID(8) = 1;
        A_ID(8) = rand() & 0xf;
        SET_WO_PORT(8,0,32);
        SET_WO_PORT(8,1,32);
    }

    if ((rand() & 7) == 0) {
        A_VALID(9) = 1;
        A_ID(9) = rand() & 0xf;
        SET_RW_PORT(9,0,64, rand() & 1);
    }
}

static inline void mainLoop()
{
    drive_stimulus();
    monitor_handshakes(dut);
}

int main(int argc, char **argv)
{
    contextp = new VerilatedContext;
    contextp->commandArgs(argc, argv);
    dut = new VPartialURAM;

    Verilated::traceEverOn(true);
    VerilatedFstC *m_trace = new VerilatedFstC;
    dut->trace(m_trace, 99);
    m_trace->open("wave/PartialURAM.fst");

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

    if (!g_model.final_check()) {
        stopFlag = 5;
    }

    if(!stopFlag) {
        printf("\033[42;32mVerilator: PartialURAM Test PASS!\033[0m\n");
    } else {
        printf("\033[41;32mVerilator: PartialURAM Test FAILED!\033[0m\n");
    }

    m_trace->close();
    delete dut;
    exit(EXIT_SUCCESS);
}

void vl_fatal(const char* filename, int line, const char* func, const char* msg) {
    std::cerr << "Fatal error occurred at " << filename << ":" << line
              << " (function: " << func << ") - " << msg << std::endl;
    stopFlag = 5;
}

void vl_stop(const char* filename, int line, const char* func) {
    std::cerr << "stop occurred at " << filename << ":" << line
              << " (function: " << func << ")" << std::endl;
    stopFlag = 5;
}
