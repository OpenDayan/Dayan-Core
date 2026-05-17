#include <stdlib.h>
#include <iostream>
#include <verilated.h>
#include "verilated_fst_c.h"
#include "verilated_vpi.h"
#include "VPartialURAM.h"
#include <vector>
#include <queue>

#include "PartialURAM_Model.h"
#include "PartialURAM_Probes.h"

// Verilua HSE DPI functions
extern "C" {
    void verilua_init();
    void verilua_final();
    void verilua_main_step_safe();
}

static bool verilua_enabled = false;

#define MAX_SIM_TIME 5000

VerilatedContext *contextp;
VPartialURAM *dut;
unsigned long long sim_time = 0;
unsigned int stopFlag = 0;

PartialURAM_Model g_model;
unsigned int g_seed = 0;

// --- Loopback test state ---
// Phase 0: random (cycle 0-199)
// Phase 1: directed writes (cycle 200-399)
// Phase 2: directed reads at same addresses (cycle 400-599)
// Phase 3: drain
int testPhase = 0;
unsigned long long phaseStartTime = 0;
static bool injectIllegal = false;  // controlled by INJECT_ILLEGAL env var
static const int PHASE_RANDOM       = 0;
static const int PHASE_WRITE        = 1;
static const int PHASE_READ         = 2;
static const int PHASE_BACKPRESSURE = 3;
static const int PHASE_INJECT       = 4;
static const int PHASE_DRAIN        = 5;
// Track how many loopback write responses (d.fire) we've received
int lbWriteRespCount = 0;
static const int BP_DURATION = 400;      // backpressure phase duration in cycles

// Fixed addresses for loopback test (aligned to 64B for ch9, also valid for 32B/8B ports)
// ch9 portBytes=64, need 64B alignment; other WO channels need 32B/8B alignment
// Use addresses that are 64B-aligned so they work for all port sizes
const uint64_t LB_ADDR_CH2  = 0x0000;  // ch2: C Store, 32B WO
const uint64_t LB_ADDR_CH5  = 0x0040;  // ch5: DMA Store, 8B WO
const uint64_t LB_ADDR_CH8  = 0x0080;  // ch8: Vec Store CE, 32B WO
const uint64_t LB_ADDR_CH9  = 0x00C0;  // ch9: Direct, 64B RW

// Deterministic data patterns for loopback writes
const uint64_t LB_DATA_CH2  = 0xDEADBEEFCAFEBABEull;
const uint64_t LB_DATA_CH5  = 0x123456789ABCDEF0ull;
const uint64_t LB_DATA_CH8  = 0x0F0F0F0F0F0F0F0Full;
const uint64_t LB_DATA_CH9  = 0xA5A5A5A5A5A5A5A5ull;

// Track how many loopback writes/reads we've issued
int lbWriteCount = 0;
int lbReadCount = 0;

extern "C" long long UltraRamRead(int id, int raddr)
{
    return (long long)g_model.uram_read(id, raddr);
}

extern "C" long long UltraRamWrite(int id, int byte_enable, int waddr, long long wdata)
{
    g_model.uram_write(id, waddr, (uint64_t)wdata, (uint8_t)byte_enable);
    return 0;
}

static inline uint64_t aligned_addr(int portBytes)
{
    uint64_t uramSize = 64ull * 16ull * 1024ull; // 64 banks * 16KB
    uint64_t maxAddr = uramSize - portBytes;
    uint64_t raw = rand() % maxAddr;
    return raw & ~(uint64_t)(portBytes - 1);
}

static inline uint64_t full_byte_enable(int portBytes)
{
    return (portBytes >= 64) ? ~0ULL : ((1ULL << portBytes) - 1ULL);
}

static inline uint32_t rand32()
{
    return (uint32_t)rand();
}

static inline uint64_t rand64()
{
    return ((uint64_t)rand32() << 32) | rand32();
}

// 普通标量端口，例如 64-bit data
template <typename T>
static inline void set_random_data(T& data)
{
    data = (T)rand64();
}

// Verilator 宽端口，例如 VlWide<8>, VlWide<16>
template <size_t N>
static inline void set_random_data(VlWide<N>& data)
{
    for (size_t i = 0; i < N; i++) {
        data[i] = rand32();
    }
}


#define A_VALID(ch) dut->io_ifs_##ch##_a_valid
#define A_ID(ch)    dut->io_ifs_##ch##_a_bits_id
#define D_READY(ch) dut->io_ifs_##ch##_d_ready

#define P_VALID(ch, p) dut->io_ifs_##ch##_a_bits_port_##p##_valid
#define P_ADDR(ch, p)  dut->io_ifs_##ch##_a_bits_port_##p##_bits_address
#define P_BE(ch, p)    dut->io_ifs_##ch##_a_bits_port_##p##_bits_byteEnable

#define P_WEN(ch, p)   dut->io_ifs_##ch##_a_bits_port_##p##_bits_writeEnable
#define P_DATA(ch, p)  dut->io_ifs_##ch##_a_bits_port_##p##_bits_data

#define SET_READ_PORT(ch, p, bytes)              \
    do {                                         \
        P_VALID(ch, p) = 1;                      \
        P_ADDR(ch, p)  = aligned_addr(bytes);    \
        P_BE(ch, p)    = full_byte_enable(bytes);\
    } while (0)

#define SET_WRITE_PORT(ch, p, bytes)             \
    do {                                         \
        P_VALID(ch, p) = 1;                      \
        P_ADDR(ch, p)  = aligned_addr(bytes);    \
        P_BE(ch, p)    = full_byte_enable(bytes);\
        set_random_data(P_DATA(ch, p));          \
    } while (0)

#define SET_RW_PORT(ch, p, bytes, wen)           \
    do {                                         \
        P_VALID(ch, p) = 1;                      \
        P_ADDR(ch, p)  = aligned_addr(bytes);    \
        P_BE(ch, p)    = full_byte_enable(bytes);\
        P_WEN(ch, p)   = wen;                    \
        set_random_data(P_DATA(ch, p));          \
    } while (0)

// Set a write port with random partial byte enable (not all bits set)
#define SET_WRITE_PORT_PARTIAL(ch, p, bytes)     \
    do {                                         \
        P_VALID(ch, p) = 1;                      \
        P_ADDR(ch, p)  = aligned_addr(bytes);    \
        uint64_t full  = full_byte_enable(bytes);\
        uint64_t mask  = ((uint64_t)1 << bytes) - 1; \
        P_BE(ch, p)    = rand64() & mask;        \
        if (P_BE(ch, p) == 0) P_BE(ch, p) = 1;  \
        set_random_data(P_DATA(ch, p));          \
    } while (0)

// Set a write port with deterministic data at a specific address
#define SET_WRITE_PORT_FIXED(ch, p, bytes, addr, pattern)  \
    do {                                                    \
        P_VALID(ch, p) = 1;                                 \
        P_ADDR(ch, p)  = addr;                              \
        P_BE(ch, p)    = full_byte_enable(bytes);           \
        set_fixed_data(P_DATA(ch, p), pattern, bytes);      \
    } while (0)

// Set a read port at a specific address
#define SET_READ_PORT_FIXED(ch, p, bytes, addr)  \
    do {                                          \
        P_VALID(ch, p) = 1;                      \
        P_ADDR(ch, p)  = addr;                   \
        P_BE(ch, p)    = full_byte_enable(bytes); \
    } while (0)

// Fill a port's data field with a repeating 64-bit pattern
template <size_t N>
static inline void set_fixed_data(VlWide<N>& data, uint64_t pattern, int portBytes) {
    // portBytes / 4 = number of 32-bit words
    int words = portBytes / 4;
    for (int i = 0; i < words && i < (int)N; i++) {
        data[i] = (uint32_t)(pattern >> ((i % 2) * 32));
    }
}

static inline void set_fixed_data(uint64_t& data, uint64_t pattern, int portBytes) {
    data = pattern;
}


static inline void mainLoop()
{
    clear_all_valid(dut);
    drive_all_ready(dut);

    // Phase transitions
    if (testPhase == PHASE_RANDOM && sim_time >= 200) {
        testPhase = PHASE_WRITE;
        phaseStartTime = sim_time;
        lbWriteCount = 0;
        printf("[LOOPBACK] Phase 1: directed writes starting at cycle %llu\n", sim_time);
    }
    // Wait for all 4 write responses before starting reads
    if (testPhase == PHASE_WRITE && lbWriteRespCount >= 4) {
        testPhase = PHASE_READ;
        phaseStartTime = sim_time;
        lbReadCount = 0;
        printf("[LOOPBACK] Phase 2: directed reads starting at cycle %llu (all write responses received)\n", sim_time);
    }
    if (testPhase == PHASE_READ && lbReadCount >= 4) {
        testPhase = PHASE_BACKPRESSURE;
        phaseStartTime = sim_time;
        printf("[BACKPRESSURE] Phase 3: random traffic with backpressure at cycle %llu\n", sim_time);
    }
    if (testPhase == PHASE_BACKPRESSURE && (sim_time - phaseStartTime) >= BP_DURATION) {
        if (injectIllegal) {
            testPhase = PHASE_INJECT;
            phaseStartTime = sim_time;
            printf("[INJECT] Phase 4: illegal request injection at cycle %llu\n", sim_time);
        } else {
            testPhase = PHASE_DRAIN;
            printf("[DRAIN] Phase 4: drain starting at cycle %llu (ran %llu bp cycles)\n", sim_time, sim_time - phaseStartTime);
        }
    }
    if (testPhase == PHASE_INJECT && (sim_time - phaseStartTime) >= 30) {
        testPhase = PHASE_DRAIN;
        printf("[DRAIN] Phase 5: drain starting at cycle %llu (ran %llu inject cycles)\n", sim_time, sim_time - phaseStartTime);
    }

    // Phase 5: drain, no new requests
    if (testPhase == PHASE_DRAIN) {
        return;
    }

    // Apply backpressure during backpressure phase and partially during random phase
    if (testPhase == PHASE_BACKPRESSURE) {
        drive_random_backpressure(dut, 50);  // 50% chance per channel
    } else if (testPhase == PHASE_RANDOM && sim_time > 100) {
        drive_random_backpressure(dut, 15);  // light backpressure in random phase
    }

    // --- Phase 0: Random traffic ---
    if (testPhase == PHASE_RANDOM) {

    // ch0: Mat A, 8 ports, 32B, read-only
    if ((rand() & 3) != 0) {
        A_VALID(0) = 1;
        A_ID(0) = rand() & 0xf;

        SET_READ_PORT(0,0,32);
        SET_READ_PORT(0,1,32);
        SET_READ_PORT(0,2,32);
        SET_READ_PORT(0,3,32);
        SET_READ_PORT(0,4,32);
        SET_READ_PORT(0,5,32);
        SET_READ_PORT(0,6,32);
        SET_READ_PORT(0,7,32);
    }

    // ch1: Mat B, 8 ports, 32B, read-only
    if ((rand() & 3) != 0) {
        A_VALID(1) = 1;
        A_ID(1) = rand() & 0xf;

        SET_READ_PORT(1,0,32);
        SET_READ_PORT(1,1,32);
        SET_READ_PORT(1,2,32);
        SET_READ_PORT(1,3,32);
        SET_READ_PORT(1,4,32);
        SET_READ_PORT(1,5,32);
        SET_READ_PORT(1,6,32);
        SET_READ_PORT(1,7,32);
    }

    // ch2: Mat C Store, 1 port, 32B, write-only
    if ((rand() & 7) == 0) {
        A_VALID(2) = 1;
        A_ID(2) = rand() & 0xf;

        SET_WRITE_PORT(2,0,32);
    }

    // ch3: Mat C Load, 1 port, 32B, read-only
    if ((rand() & 7) == 0) {
        A_VALID(3) = 1;
        A_ID(3) = rand() & 0xf;

        SET_READ_PORT(3,0,32);
    }

    // ch4: DMA Load, 8 ports, 8B, read-only
    if ((rand() & 3) == 0) {
        A_VALID(4) = 1;
        A_ID(4) = rand() & 0xf;

        SET_READ_PORT(4,0,8);
        SET_READ_PORT(4,1,8);
        SET_READ_PORT(4,2,8);
        SET_READ_PORT(4,3,8);
        SET_READ_PORT(4,4,8);
        SET_READ_PORT(4,5,8);
        SET_READ_PORT(4,6,8);
        SET_READ_PORT(4,7,8);
    }

    // ch5: DMA Store, 8 ports, 8B, write-only
    if ((rand() & 3) == 0) {
        A_VALID(5) = 1;
        A_ID(5) = rand() & 0xf;

        SET_WRITE_PORT(5,0,8);
        SET_WRITE_PORT(5,1,8);
        SET_WRITE_PORT(5,2,8);
        SET_WRITE_PORT(5,3,8);
        SET_WRITE_PORT(5,4,8);
        SET_WRITE_PORT(5,5,8);
        SET_WRITE_PORT(5,6,8);
        SET_WRITE_PORT(5,7,8);
    }

    // ch6: Vec Load A, 1 port, 32B, read-only
    if ((rand() & 7) == 0) {
        A_VALID(6) = 1;
        A_ID(6) = rand() & 0xf;

        SET_READ_PORT(6,0,32);
    }

    // ch7: Vec Load B, 1 port, 32B, read-only
    if ((rand() & 7) == 0) {
        A_VALID(7) = 1;
        A_ID(7) = rand() & 0xf;

        SET_READ_PORT(7,0,32);
    }

    // ch8: Vec Store CE, 2 ports, 32B, write-only
    if ((rand() & 7) == 0) {
        A_VALID(8) = 1;
        A_ID(8) = rand() & 0xf;

        SET_WRITE_PORT(8,0,32);
        SET_WRITE_PORT(8,1,32);
    }

    // ch9: Direct Load/Store, 1 port, 64B, read-write
    if ((rand() & 7) == 0) {
        A_VALID(9) = 1;
        A_ID(9) = rand() & 0xf;

        bool wen = rand() & 1;
        SET_RW_PORT(9,0,64, wen);
    }
    } // end PHASE_RANDOM

    // --- Phase 1: Directed writes with known data ---
    // Issue one write per WO/RW channel, each with a unique id.
    // mainLoop sets valid; lbWriteCount advances in monitor_handshakes
    // when FIRE_A is detected.
    if (testPhase == PHASE_WRITE) {
        // ch2: C Store, 32B WO — id=0
        if (lbWriteCount == 0) {
            A_VALID(2) = 1;
            A_ID(2) = 0;
            SET_WRITE_PORT_FIXED(2,0,32, LB_ADDR_CH2, LB_DATA_CH2);
        }
        // ch5: DMA Store, 8B WO — id=1
        else if (lbWriteCount == 1) {
            A_VALID(5) = 1;
            A_ID(5) = 1;
            P_VALID(5,0) = 1; P_ADDR(5,0) = LB_ADDR_CH5; P_BE(5,0) = full_byte_enable(8);
            set_fixed_data(P_DATA(5,0), LB_DATA_CH5, 8);
        }
        // ch8: Vec Store CE, 32B WO — id=2
        else if (lbWriteCount == 2) {
            A_VALID(8) = 1;
            A_ID(8) = 2;
            SET_WRITE_PORT_FIXED(8,0,32, LB_ADDR_CH8, LB_DATA_CH8);
            SET_WRITE_PORT_FIXED(8,1,32, LB_ADDR_CH8 + 32, LB_DATA_CH8);
        }
        // ch9: Direct, 64B RW (write) — id=3
        else if (lbWriteCount == 3) {
            A_VALID(9) = 1;
            A_ID(9) = 3;
            P_VALID(9,0) = 1;
            P_ADDR(9,0) = LB_ADDR_CH9;
            P_BE(9,0) = full_byte_enable(64);
            P_WEN(9,0) = 1;
            set_fixed_data(P_DATA(9,0), LB_DATA_CH9, 64);
        }
    }

    // --- Phase 2: Directed reads at the same addresses ---
    if (testPhase == PHASE_READ) {
        // ch3: C Load, 32B RO — read back ch2's address, id=0
        if (lbReadCount == 0) {
            A_VALID(3) = 1;
            A_ID(3) = 0;
            SET_READ_PORT_FIXED(3,0,32, LB_ADDR_CH2);
        }
        // ch4: DMA Load, 8B RO — read back ch5's address, id=1
        else if (lbReadCount == 1) {
            A_VALID(4) = 1;
            A_ID(4) = 1;
            SET_READ_PORT_FIXED(4,0,8, LB_ADDR_CH5);
        }
        // ch6: Vec Load A, 32B RO — read back ch8's address, id=2
        else if (lbReadCount == 2) {
            A_VALID(6) = 1;
            A_ID(6) = 2;
            SET_READ_PORT_FIXED(6,0,32, LB_ADDR_CH8);
        }
        // ch9: Direct, 64B RW (read) — read back own address, id=3
        else if (lbReadCount == 3) {
            A_VALID(9) = 1;
            A_ID(9) = 3;
            P_VALID(9,0) = 1;
            P_ADDR(9,0) = LB_ADDR_CH9;
            P_BE(9,0) = full_byte_enable(64);
            P_WEN(9,0) = 0;
        }
    }

    // --- Phase 3: Random traffic with heavy backpressure ---
    if (testPhase == PHASE_BACKPRESSURE) {
        // Same traffic pattern as random phase but with aggressive backpressure
        // ch0: Mat A, 8 ports, 32B, read-only
        if ((rand() & 3) != 0) {
            A_VALID(0) = 1; A_ID(0) = rand() & 0xf;
            SET_READ_PORT(0,0,32); SET_READ_PORT(0,1,32);
            SET_READ_PORT(0,2,32); SET_READ_PORT(0,3,32);
            SET_READ_PORT(0,4,32); SET_READ_PORT(0,5,32);
            SET_READ_PORT(0,6,32); SET_READ_PORT(0,7,32);
        }
        // ch1: Mat B
        if ((rand() & 3) != 0) {
            A_VALID(1) = 1; A_ID(1) = rand() & 0xf;
            SET_READ_PORT(1,0,32); SET_READ_PORT(1,1,32);
            SET_READ_PORT(1,2,32); SET_READ_PORT(1,3,32);
            SET_READ_PORT(1,4,32); SET_READ_PORT(1,5,32);
            SET_READ_PORT(1,6,32); SET_READ_PORT(1,7,32);
        }
        // ch2: C Store (write) — mix full and partial byte enables
        if ((rand() & 7) == 0) {
            A_VALID(2) = 1; A_ID(2) = rand() & 0xf;
            if (rand() & 1) SET_WRITE_PORT(2,0,32);
            else            SET_WRITE_PORT_PARTIAL(2,0,32);
        }
        // ch3: C Load
        if ((rand() & 7) == 0) {
            A_VALID(3) = 1; A_ID(3) = rand() & 0xf;
            SET_READ_PORT(3,0,32);
        }
        // ch4: DMA Load
        if ((rand() & 3) != 0) {
            A_VALID(4) = 1; A_ID(4) = rand() & 0xf;
            SET_READ_PORT(4,0,8); SET_READ_PORT(4,1,8);
            SET_READ_PORT(4,2,8); SET_READ_PORT(4,3,8);
            SET_READ_PORT(4,4,8); SET_READ_PORT(4,5,8);
            SET_READ_PORT(4,6,8); SET_READ_PORT(4,7,8);
        }
        // ch5: DMA Store (write) — mix full and partial byte enables
        if ((rand() & 3) != 0) {
            A_VALID(5) = 1; A_ID(5) = rand() & 0xf;
            if (rand() & 1) {
                SET_WRITE_PORT(5,0,8); SET_WRITE_PORT(5,1,8);
                SET_WRITE_PORT(5,2,8); SET_WRITE_PORT(5,3,8);
                SET_WRITE_PORT(5,4,8); SET_WRITE_PORT(5,5,8);
                SET_WRITE_PORT(5,6,8); SET_WRITE_PORT(5,7,8);
            } else {
                SET_WRITE_PORT_PARTIAL(5,0,8); SET_WRITE_PORT_PARTIAL(5,1,8);
                SET_WRITE_PORT_PARTIAL(5,2,8); SET_WRITE_PORT_PARTIAL(5,3,8);
                SET_WRITE_PORT_PARTIAL(5,4,8); SET_WRITE_PORT_PARTIAL(5,5,8);
                SET_WRITE_PORT_PARTIAL(5,6,8); SET_WRITE_PORT_PARTIAL(5,7,8);
            }
        }
        // ch6: Vec Load A
        if ((rand() & 7) == 0) {
            A_VALID(6) = 1; A_ID(6) = rand() & 0xf;
            SET_READ_PORT(6,0,32);
        }
        // ch7: Vec Load B
        if ((rand() & 7) == 0) {
            A_VALID(7) = 1; A_ID(7) = rand() & 0xf;
            SET_READ_PORT(7,0,32);
        }
        // ch8: Vec Store CE (write) — mix full and partial
        if ((rand() & 7) == 0) {
            A_VALID(8) = 1; A_ID(8) = rand() & 0xf;
            if (rand() & 1) { SET_WRITE_PORT(8,0,32); SET_WRITE_PORT(8,1,32); }
            else            { SET_WRITE_PORT_PARTIAL(8,0,32); SET_WRITE_PORT_PARTIAL(8,1,32); }
        }
        // ch9: Direct RW
        if ((rand() & 3) != 0) {
            A_VALID(9) = 1; A_ID(9) = rand() & 0xf;
            bool wen = rand() & 1;
            SET_RW_PORT(9,0,64, wen);
        }
    }

    // --- Phase 4: Inject illegal requests to verify Monitor ---
    if (testPhase == PHASE_INJECT) {
        // Only inject once at the start of the phase
        static int injectDone = 0;
        if (injectDone) return;
        injectDone = 1;

        printf("[INJECT] Sending 5 illegal requests...\n");

        // Inject 1: ch0 (RO, 32B) — address out of range
        A_VALID(0) = 1; A_ID(0) = 0;
        P_VALID(0,0) = 1;
        P_ADDR(0,0) = 0xFFFFF;   // >= 1MB, out of range
        P_BE(0,0) = 0xFFFFFFFF;

        // Inject 2: ch3 (RO, 32B) — address not aligned to 32B
        A_VALID(3) = 1; A_ID(3) = 0;
        P_VALID(3,0) = 1;
        P_ADDR(3,0) = 0x0001;    // not 32B-aligned
        P_BE(3,0) = 0xFFFFFFFF;

        // Inject 3: ch9 (RW, 64B) — byteEnable exceeds 64-bit width
        // ch9 has 64-bit BE field; for 64B port max BE = 0xFFFFFFFFFFFFFFFF
        // We set a value > 64-bit can't hold, so instead test on ch0 (32B)
        // where BE is 32-bit. For 32B port max=0xFFFFFFFF, can't exceed in C++.
        // Use ch9 with a BE bit set beyond portBytes=64 — not possible since 64B fills 64-bit.
        // Alternative: test on ch2 (WO, 32B) with addr misalignment instead.
        // Let's inject ch9 read with addr=0x0003 (not 64B aligned)
        A_VALID(9) = 1; A_ID(9) = 15;
        P_VALID(9,0) = 1;
        P_ADDR(9,0) = 0x0003;    // not 64B-aligned
        P_BE(9,0) = 0xFFFFFFFFFFFFFFFFULL;
        P_WEN(9,0) = 0;

        // Inject 4: ch6 (RO, 32B) — byteEnable = 0 with port_valid = 1
        A_VALID(6) = 1; A_ID(6) = 0;
        P_VALID(6,0) = 1;
        P_ADDR(6,0) = 0x0000;
        P_BE(6,0) = 0;           // all-zero byteEnable

        // Inject 5: ch5 (WO, 8B) — address not aligned to 8B
        A_VALID(5) = 1; A_ID(5) = 0;
        P_VALID(5,0) = 1;
        P_ADDR(5,0) = 0x0003;    // not 8B-aligned
        P_BE(5,0) = 0xFF;
        set_random_data(P_DATA(5,0));

        printf("[INJECT] 5 illegal requests sent\n");
    }
}


int main(int argc, char **argv)
{
    // Seed control: --seed <N> or SEED env var, default random
    const char *envSeed = getenv("SEED");
    if (envSeed) g_seed = (unsigned int)strtoul(envSeed, nullptr, 10);
    for (int i = 1; i < argc - 1; i++) {
        if (strcmp(argv[i], "--seed") == 0) {
            g_seed = (unsigned int)strtoul(argv[i + 1], nullptr, 10);
        }
    }
    if (g_seed == 0) g_seed = (unsigned int)time(nullptr);
    srand(g_seed);
    injectIllegal = (getenv("INJECT_ILLEGAL") != nullptr);
    printf("PartialURAM Test seed=%u inject_illegal=%d\n", g_seed, injectIllegal);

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

    // Initialize Verilua HSE if VERILUA_CFG is set
    if (getenv("VERILUA_CFG")) {
        verilua_init();
        verilua_enabled = true;
        printf("[HSE] Verilua initialized, cfg=%s\n", getenv("VERILUA_CFG"));
    }

    while (sim_time < MAX_SIM_TIME)
    {
        dut->clock ^= 1;
        dut->eval();

        if (verilua_enabled) VerilatedVpi::callCbs(cbReadWriteSynch);

        mainLoop();

        m_trace->dump(contextp->time());
        contextp->timeInc(1);

        dut->clock ^= 1;
        dut->eval();

        if (verilua_enabled) {
            VerilatedVpi::callCbs(cbReadOnlySynch);
            verilua_main_step_safe();
        }

        monitor_handshakes(dut);

        m_trace->dump(contextp->time());
        contextp->timeInc(1);

        sim_time++;

        if(stopFlag != 0) {
            if((--stopFlag) == 1) break;
        }
    }

    if (verilua_enabled) {
        verilua_final();
        printf("[HSE] Verilua finalized\n");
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
