#ifndef PARTIAL_URAM_PROBES_H
#define PARTIAL_URAM_PROBES_H

#include "PartialURAM_Model.h"

extern PartialURAM_Model g_model;

#define A_VALID(ch) dut->io_ifs_##ch##_a_valid
#define A_READY(ch) dut->io_ifs_##ch##_a_ready
#define A_ID(ch)    dut->io_ifs_##ch##_a_bits_id

#define D_VALID(ch) dut->io_ifs_##ch##_d_valid
#define D_READY(ch) dut->io_ifs_##ch##_d_ready
#define D_ID(ch)    dut->io_ifs_##ch##_d_bits_id

#define P_VALID(ch, p) dut->io_ifs_##ch##_a_bits_port_##p##_valid
#define P_ADDR(ch, p)  dut->io_ifs_##ch##_a_bits_port_##p##_bits_address
#define P_BE(ch, p)    dut->io_ifs_##ch##_a_bits_port_##p##_bits_byteEnable

#define P_WEN(ch, p)   dut->io_ifs_##ch##_a_bits_port_##p##_bits_writeEnable

// Response data macros - only exist for readable channels
#define D_DATA(ch, p)  dut->io_ifs_##ch##_d_bits_data_##p

// Helper: extract bytes from VlWide<N> (little-endian, 32-bit words)
template <size_t N>
static inline void extract_vlwide_bytes(const VlWide<N>& w, int portBytes, uint8_t* out) {
    for (int i = 0; i < portBytes; i++) {
        int word = i / 4;
        int byte = i % 4;
        out[i] = (w[word] >> (byte * 8)) & 0xff;
    }
}

// Helper: extract bytes from uint64_t
static inline void extract_u64_bytes(uint64_t val, int portBytes, uint8_t* out) {
    for (int i = 0; i < portBytes; i++) {
        out[i] = (val >> (i * 8)) & 0xff;
    }
}

#define FIRE_A(ch) (A_VALID(ch) && A_READY(ch))
#define FIRE_D(ch) (D_VALID(ch) && D_READY(ch))

#define MON_READ_ONLY_CH(ch, ports)                     \
    do {                                                \
        if (FIRE_A(ch)) {                               \
            uint32_t active = 0;                        \
            for (int i = 0; i < ports; i++) {           \
                /* expanded manually below if needed */ \
            }                                           \
        }                                               \
    } while (0)

#define CHECK_PORT_RO(ch, p, active, pInfo)                    \
    do {                                                \
        if (P_VALID(ch, p)) {                           \
            active |= (1u << p);                        \
            pInfo.addr[p] = P_ADDR(ch, p);             \
            pInfo.byteEnable[p] = P_BE(ch, p);         \
            pInfo.isWrite[p] = false;                   \
            g_model.check_lane_req(                     \
                ch, p, P_ADDR(ch, p), P_BE(ch, p), false); \
        }                                               \
    } while (0)

#define CHECK_PORT_WO(ch, p, active, writeMask, pInfo)          \
    do {                                                 \
        if (P_VALID(ch, p)) {                            \
            active |= (1u << p);                         \
            writeMask |= (1u << p);                      \
            pInfo.addr[p] = P_ADDR(ch, p);              \
            pInfo.byteEnable[p] = P_BE(ch, p);          \
            pInfo.isWrite[p] = true;                     \
            g_model.check_lane_req(                      \
                ch, p, P_ADDR(ch, p), P_BE(ch, p), true); \
        }                                                \
    } while (0)

#define CHECK_PORT_RW(ch, p, active, writeMask, pInfo)          \
    do {                                                 \
        if (P_VALID(ch, p)) {                            \
            bool isWrite = P_WEN(ch, p);                 \
            active |= (1u << p);                         \
            if (isWrite) writeMask |= (1u << p);         \
            pInfo.addr[p] = P_ADDR(ch, p);              \
            pInfo.byteEnable[p] = P_BE(ch, p);          \
            pInfo.isWrite[p] = isWrite;                  \
            g_model.check_lane_req(                      \
                ch, p, P_ADDR(ch, p), P_BE(ch, p), isWrite); \
        }                                                \
    } while (0)

static inline void monitor_reqs(VPartialURAM* dut) {
    uint32_t active, writeMask;
    PortReqInfo pInfo;

    if (FIRE_A(0)) {
        active = 0; writeMask = 0; memset(&pInfo, 0, sizeof(pInfo));
        CHECK_PORT_RO(0,0,active,pInfo); CHECK_PORT_RO(0,1,active,pInfo);
        CHECK_PORT_RO(0,2,active,pInfo); CHECK_PORT_RO(0,3,active,pInfo);
        CHECK_PORT_RO(0,4,active,pInfo); CHECK_PORT_RO(0,5,active,pInfo);
        CHECK_PORT_RO(0,6,active,pInfo); CHECK_PORT_RO(0,7,active,pInfo);
        g_model.push_req(0, A_ID(0), active, writeMask, pInfo);
    }

    if (FIRE_A(1)) {
        active = 0; writeMask = 0; memset(&pInfo, 0, sizeof(pInfo));
        CHECK_PORT_RO(1,0,active,pInfo); CHECK_PORT_RO(1,1,active,pInfo);
        CHECK_PORT_RO(1,2,active,pInfo); CHECK_PORT_RO(1,3,active,pInfo);
        CHECK_PORT_RO(1,4,active,pInfo); CHECK_PORT_RO(1,5,active,pInfo);
        CHECK_PORT_RO(1,6,active,pInfo); CHECK_PORT_RO(1,7,active,pInfo);
        g_model.push_req(1, A_ID(1), active, writeMask, pInfo);
    }

    if (FIRE_A(2)) {
        active = 0; writeMask = 0; memset(&pInfo, 0, sizeof(pInfo));
        CHECK_PORT_WO(2,0,active,writeMask,pInfo);
        g_model.push_req(2, A_ID(2), active, writeMask, pInfo);
    }

    if (FIRE_A(3)) {
        active = 0; writeMask = 0; memset(&pInfo, 0, sizeof(pInfo));
        CHECK_PORT_RO(3,0,active,pInfo);
        g_model.push_req(3, A_ID(3), active, writeMask, pInfo);
    }

    if (FIRE_A(4)) {
        active = 0; writeMask = 0; memset(&pInfo, 0, sizeof(pInfo));
        CHECK_PORT_RO(4,0,active,pInfo); CHECK_PORT_RO(4,1,active,pInfo);
        CHECK_PORT_RO(4,2,active,pInfo); CHECK_PORT_RO(4,3,active,pInfo);
        CHECK_PORT_RO(4,4,active,pInfo); CHECK_PORT_RO(4,5,active,pInfo);
        CHECK_PORT_RO(4,6,active,pInfo); CHECK_PORT_RO(4,7,active,pInfo);
        g_model.push_req(4, A_ID(4), active, writeMask, pInfo);
    }

    if (FIRE_A(5)) {
        active = 0; writeMask = 0; memset(&pInfo, 0, sizeof(pInfo));
        CHECK_PORT_WO(5,0,active,writeMask,pInfo); CHECK_PORT_WO(5,1,active,writeMask,pInfo);
        CHECK_PORT_WO(5,2,active,writeMask,pInfo); CHECK_PORT_WO(5,3,active,writeMask,pInfo);
        CHECK_PORT_WO(5,4,active,writeMask,pInfo); CHECK_PORT_WO(5,5,active,writeMask,pInfo);
        CHECK_PORT_WO(5,6,active,writeMask,pInfo); CHECK_PORT_WO(5,7,active,writeMask,pInfo);
        g_model.push_req(5, A_ID(5), active, writeMask, pInfo);
    }

    if (FIRE_A(6)) {
        active = 0; writeMask = 0; memset(&pInfo, 0, sizeof(pInfo));
        CHECK_PORT_RO(6,0,active,pInfo);
        g_model.push_req(6, A_ID(6), active, writeMask, pInfo);
    }

    if (FIRE_A(7)) {
        active = 0; writeMask = 0; memset(&pInfo, 0, sizeof(pInfo));
        CHECK_PORT_RO(7,0,active,pInfo);
        g_model.push_req(7, A_ID(7), active, writeMask, pInfo);
    }

    if (FIRE_A(8)) {
        active = 0; writeMask = 0; memset(&pInfo, 0, sizeof(pInfo));
        CHECK_PORT_WO(8,0,active,writeMask,pInfo);
        CHECK_PORT_WO(8,1,active,writeMask,pInfo);
        g_model.push_req(8, A_ID(8), active, writeMask, pInfo);
    }

    if (FIRE_A(9)) {
        active = 0; writeMask = 0; memset(&pInfo, 0, sizeof(pInfo));
        CHECK_PORT_RW(9,0,active,writeMask,pInfo);
        g_model.push_req(9, A_ID(9), active, writeMask, pInfo);
    }
}

static inline void monitor_resps(VPartialURAM* dut) {
    // Buffer for extracting port data (max 8 ports * 64 bytes)
    static uint8_t respBuf[8 * 64];

    // ch0: Mat A, 8 ports, 32B, VlWide<8> per port
    if (FIRE_D(0)) {
        extract_vlwide_bytes(D_DATA(0,0), 32, &respBuf[0*32]);
        extract_vlwide_bytes(D_DATA(0,1), 32, &respBuf[1*32]);
        extract_vlwide_bytes(D_DATA(0,2), 32, &respBuf[2*32]);
        extract_vlwide_bytes(D_DATA(0,3), 32, &respBuf[3*32]);
        extract_vlwide_bytes(D_DATA(0,4), 32, &respBuf[4*32]);
        extract_vlwide_bytes(D_DATA(0,5), 32, &respBuf[5*32]);
        extract_vlwide_bytes(D_DATA(0,6), 32, &respBuf[6*32]);
        extract_vlwide_bytes(D_DATA(0,7), 32, &respBuf[7*32]);
        g_model.pop_resp(0, D_ID(0), respBuf);
    }

    // ch1: Mat B, 8 ports, 32B, VlWide<8> per port
    if (FIRE_D(1)) {
        extract_vlwide_bytes(D_DATA(1,0), 32, &respBuf[0*32]);
        extract_vlwide_bytes(D_DATA(1,1), 32, &respBuf[1*32]);
        extract_vlwide_bytes(D_DATA(1,2), 32, &respBuf[2*32]);
        extract_vlwide_bytes(D_DATA(1,3), 32, &respBuf[3*32]);
        extract_vlwide_bytes(D_DATA(1,4), 32, &respBuf[4*32]);
        extract_vlwide_bytes(D_DATA(1,5), 32, &respBuf[5*32]);
        extract_vlwide_bytes(D_DATA(1,6), 32, &respBuf[6*32]);
        extract_vlwide_bytes(D_DATA(1,7), 32, &respBuf[7*32]);
        g_model.pop_resp(1, D_ID(1), respBuf);
    }

    // ch2: Mat C Store, write-only, no data
    if (FIRE_D(2)) g_model.pop_resp(2, D_ID(2));

    // ch3: Mat C Load, 1 port, 32B, VlWide<8>
    if (FIRE_D(3)) {
        extract_vlwide_bytes(D_DATA(3, 0), 32, respBuf);
        g_model.pop_resp(3, D_ID(3), respBuf);
    }

    // ch4: DMA Load, 8 ports, 8B, uint64_t per port
    if (FIRE_D(4)) {
        extract_u64_bytes(D_DATA(4,0), 8, &respBuf[0*8]);
        extract_u64_bytes(D_DATA(4,1), 8, &respBuf[1*8]);
        extract_u64_bytes(D_DATA(4,2), 8, &respBuf[2*8]);
        extract_u64_bytes(D_DATA(4,3), 8, &respBuf[3*8]);
        extract_u64_bytes(D_DATA(4,4), 8, &respBuf[4*8]);
        extract_u64_bytes(D_DATA(4,5), 8, &respBuf[5*8]);
        extract_u64_bytes(D_DATA(4,6), 8, &respBuf[6*8]);
        extract_u64_bytes(D_DATA(4,7), 8, &respBuf[7*8]);
        g_model.pop_resp(4, D_ID(4), respBuf);
    }

    // ch5: DMA Store, write-only, no data
    if (FIRE_D(5)) g_model.pop_resp(5, D_ID(5));

    // ch6: Vec Load A, 1 port, 32B, VlWide<8>
    if (FIRE_D(6)) {
        extract_vlwide_bytes(D_DATA(6, 0), 32, respBuf);
        g_model.pop_resp(6, D_ID(6), respBuf);
    }

    // ch7: Vec Load B, 1 port, 32B, VlWide<8>
    if (FIRE_D(7)) {
        extract_vlwide_bytes(D_DATA(7, 0), 32, respBuf);
        g_model.pop_resp(7, D_ID(7), respBuf);
    }

    // ch8: Vec Store CE, write-only, no data
    if (FIRE_D(8)) g_model.pop_resp(8, D_ID(8));

    // ch9: Direct Load/Store, 1 port, 64B, VlWide<16>
    if (FIRE_D(9)) {
        extract_vlwide_bytes(D_DATA(9, 0), 64, respBuf);
        g_model.pop_resp(9, D_ID(9), respBuf);
    }
}

// Loopback test counters (defined in PartialURAMTest.cpp)
extern int lbWriteCount;
extern int lbReadCount;
extern int lbWriteRespCount;
extern int testPhase;

// Loopback expected data (defined in PartialURAMTest.cpp)
extern const uint64_t LB_DATA_CH2;
extern const uint64_t LB_DATA_CH5;
extern const uint64_t LB_DATA_CH8;
extern const uint64_t LB_DATA_CH9;

// Verify loopback read response data against expected pattern.
// Each port's data is extracted as bytes and compared to the repeating 64-bit pattern.
static inline bool verify_lb_data(const uint8_t* data, int portBytes, uint64_t pattern) {
    for (int i = 0; i < portBytes; i++) {
        uint8_t expected = (pattern >> ((i % 8) * 8)) & 0xff;
        if (data[i] != expected) return false;
    }
    return true;
}

// Track which loopback responses we've verified (bitmask)
static int lbRespVerified = 0;  // bit 0=ch3, bit 1=ch4, bit 2=ch6, bit 3=ch9

// Check loopback read responses — match by channel, not by order
static inline void check_loopback_resps(VPartialURAM* dut) {
    if (testPhase < 2) return;  // only during/after PHASE_READ

    static uint8_t respBuf[64];

    // ch3: C Load, 32B — should match ch2's written data
    if (FIRE_D(3) && !(lbRespVerified & 1)) {
        extract_vlwide_bytes(D_DATA(3, 0), 32, respBuf);
        if (verify_lb_data(respBuf, 32, LB_DATA_CH2)) {
            printf("[LB-OK] ch3 read back ch2 data verified\n");
        } else {
            printf("[LB-WARN] ch3 read data mismatch at LB_ADDR_CH2 (expected 0x%016llx)\n",
                   (unsigned long long)LB_DATA_CH2);
        }
        lbRespVerified |= 1;
    }
    // ch4: DMA Load, 8B — should match ch5's written data (id=1)
    if (FIRE_D(4) && D_ID(4) == 1 && !(lbRespVerified & 2)) {
        extract_u64_bytes(D_DATA(4, 0), 8, respBuf);
        if (verify_lb_data(respBuf, 8, LB_DATA_CH5)) {
            printf("[LB-OK] ch4 read back ch5 data verified\n");
        } else {
            printf("[LB-WARN] ch4 read data mismatch at LB_ADDR_CH5 (expected 0x%016llx)\n",
                   (unsigned long long)LB_DATA_CH5);
        }
        lbRespVerified |= 2;
    }
    // ch6: Vec Load A, 32B — should match ch8's written data
    if (FIRE_D(6) && !(lbRespVerified & 4)) {
        extract_vlwide_bytes(D_DATA(6, 0), 32, respBuf);
        if (verify_lb_data(respBuf, 32, LB_DATA_CH8)) {
            printf("[LB-OK] ch6 read back ch8 data verified\n");
        } else {
            printf("[LB-WARN] ch6 read data mismatch at LB_ADDR_CH8 (expected 0x%016llx)\n",
                   (unsigned long long)LB_DATA_CH8);
        }
        lbRespVerified |= 4;
    }
    // ch9: Direct, 64B — should match ch9's own written data (id=3)
    if (FIRE_D(9) && D_ID(9) == 3 && !(lbRespVerified & 8)) {
        extract_vlwide_bytes(D_DATA(9, 0), 64, respBuf);
        if (verify_lb_data(respBuf, 64, LB_DATA_CH9)) {
            printf("[LB-OK] ch9 read back own data verified\n");
        } else {
            printf("[LB-ERROR] ch9 read data mismatch at LB_ADDR_CH9 (expected 0x%016llx) — possible bank write missing\n",
                   (unsigned long long)LB_DATA_CH9);
            // This is a real DUT bug: some URAM banks may not receive the write
        }
        lbRespVerified |= 8;
    }
}

static inline void monitor_handshakes(VPartialURAM* dut) {
    monitor_reqs(dut);
    monitor_resps(dut);
    check_loopback_resps(dut);

    // Advance loopback write/read counters when a.fire is detected
    // for the corresponding channel in the correct phase
    if (testPhase == 1) { // PHASE_WRITE
        int next = lbWriteCount;
        if (next == 0 && FIRE_A(2)) next = 1;
        else if (next == 1 && FIRE_A(5)) next = 2;
        else if (next == 2 && FIRE_A(8)) next = 3;
        else if (next == 3 && FIRE_A(9)) next = 4;
        if (next != lbWriteCount) {
            printf("[LB-W] ch fired, lbWriteCount %d -> %d\n", lbWriteCount, next);
            lbWriteCount = next;
        }
    }
    // Count write d.fire responses during PHASE_WRITE
    if (testPhase == 1) {
        int oldCount = lbWriteRespCount;
        if (lbWriteCount >= 1 && FIRE_D(2)) lbWriteRespCount++;
        if (lbWriteCount >= 2 && FIRE_D(5)) lbWriteRespCount++;
        if (lbWriteCount >= 3 && FIRE_D(8)) lbWriteRespCount++;
        if (lbWriteCount >= 4 && FIRE_D(9)) lbWriteRespCount++;
        if (lbWriteRespCount != oldCount) {
            printf("[LB-W-RESP] write response received, lbWriteRespCount %d -> %d\n", oldCount, lbWriteRespCount);
        }
    }
    if (testPhase == 2) { // PHASE_READ
        int next = lbReadCount;
        if (next == 0 && FIRE_A(3)) next = 1;
        else if (next == 1 && FIRE_A(4)) next = 2;
        else if (next == 2 && FIRE_A(6)) next = 3;
        else if (next == 3 && FIRE_A(9)) next = 4;
        if (next != lbReadCount) {
            printf("[LB-R] ch fired, lbReadCount %d -> %d\n", lbReadCount, next);
            lbReadCount = next;
        }
    }
    // Track backpressure phase request count for progress reporting
    static int bpPhaseStartReq = 0;
    if (testPhase == 3 && bpPhaseStartReq == 0) {
        bpPhaseStartReq = 1; // mark entered
    }
}

static inline void clear_all_valid(VPartialURAM* dut)
{
    A_VALID(0) = 0;
    A_VALID(1) = 0;
    A_VALID(2) = 0;
    A_VALID(3) = 0;
    A_VALID(4) = 0;
    A_VALID(5) = 0;
    A_VALID(6) = 0;
    A_VALID(7) = 0;
    A_VALID(8) = 0;
    A_VALID(9) = 0;

    P_VALID(0,0) = 0; P_VALID(0,1) = 0; P_VALID(0,2) = 0; P_VALID(0,3) = 0;
    P_VALID(0,4) = 0; P_VALID(0,5) = 0; P_VALID(0,6) = 0; P_VALID(0,7) = 0;

    P_VALID(1,0) = 0; P_VALID(1,1) = 0; P_VALID(1,2) = 0; P_VALID(1,3) = 0;
    P_VALID(1,4) = 0; P_VALID(1,5) = 0; P_VALID(1,6) = 0; P_VALID(1,7) = 0;

    P_VALID(2,0) = 0;
    P_VALID(3,0) = 0;

    P_VALID(4,0) = 0; P_VALID(4,1) = 0; P_VALID(4,2) = 0; P_VALID(4,3) = 0;
    P_VALID(4,4) = 0; P_VALID(4,5) = 0; P_VALID(4,6) = 0; P_VALID(4,7) = 0;

    P_VALID(5,0) = 0; P_VALID(5,1) = 0; P_VALID(5,2) = 0; P_VALID(5,3) = 0;
    P_VALID(5,4) = 0; P_VALID(5,5) = 0; P_VALID(5,6) = 0; P_VALID(5,7) = 0;

    P_VALID(6,0) = 0;
    P_VALID(7,0) = 0;

    P_VALID(8,0) = 0;
    P_VALID(8,1) = 0;

    P_VALID(9,0) = 0;
}

static inline void drive_all_ready(VPartialURAM* dut)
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

// Randomly de-assert D_READY for some channels to create backpressure.
// backpressure_prob: 0-100, probability per channel per cycle.
// Called after drive_all_ready to override specific channels.
static inline void drive_random_backpressure(VPartialURAM* dut, int backpressure_prob)
{
    if (backpressure_prob <= 0) return;
    for (int ch = 0; ch < 10; ch++) {
        if ((rand() % 100) < backpressure_prob) {
            switch(ch) {
                case 0: D_READY(0) = 0; break;
                case 1: D_READY(1) = 0; break;
                case 2: D_READY(2) = 0; break;
                case 3: D_READY(3) = 0; break;
                case 4: D_READY(4) = 0; break;
                case 5: D_READY(5) = 0; break;
                case 6: D_READY(6) = 0; break;
                case 7: D_READY(7) = 0; break;
                case 8: D_READY(8) = 0; break;
                case 9: D_READY(9) = 0; break;
            }
        }
    }
}



#endif
