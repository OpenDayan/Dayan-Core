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

#define CHECK_PORT_RO(ch, p, active)                    \
    do {                                                \
        if (P_VALID(ch, p)) {                           \
            active |= (1u << p);                        \
            g_model.check_lane_req(                     \
                ch, p, P_ADDR(ch, p), P_BE(ch, p), false); \
        }                                               \
    } while (0)

#define CHECK_PORT_WO(ch, p, active, writeMask)          \
    do {                                                 \
        if (P_VALID(ch, p)) {                            \
            active |= (1u << p);                         \
            writeMask |= (1u << p);                      \
            g_model.check_lane_req(                      \
                ch, p, P_ADDR(ch, p), P_BE(ch, p), true); \
        }                                                \
    } while (0)

#define CHECK_PORT_RW(ch, p, active, writeMask)          \
    do {                                                 \
        if (P_VALID(ch, p)) {                            \
            bool isWrite = P_WEN(ch, p);                 \
            active |= (1u << p);                         \
            if (isWrite) writeMask |= (1u << p);         \
            g_model.check_lane_req(                      \
                ch, p, P_ADDR(ch, p), P_BE(ch, p), isWrite); \
        }                                                \
    } while (0)

static inline void monitor_reqs(VPartialURAM* dut) {
    uint32_t active, writeMask;

    if (FIRE_A(0)) {
        active = 0; writeMask = 0;
        CHECK_PORT_RO(0,0,active); CHECK_PORT_RO(0,1,active);
        CHECK_PORT_RO(0,2,active); CHECK_PORT_RO(0,3,active);
        CHECK_PORT_RO(0,4,active); CHECK_PORT_RO(0,5,active);
        CHECK_PORT_RO(0,6,active); CHECK_PORT_RO(0,7,active);
        g_model.push_req(0, A_ID(0), active, writeMask);
    }

    if (FIRE_A(1)) {
        active = 0; writeMask = 0;
        CHECK_PORT_RO(1,0,active); CHECK_PORT_RO(1,1,active);
        CHECK_PORT_RO(1,2,active); CHECK_PORT_RO(1,3,active);
        CHECK_PORT_RO(1,4,active); CHECK_PORT_RO(1,5,active);
        CHECK_PORT_RO(1,6,active); CHECK_PORT_RO(1,7,active);
        g_model.push_req(1, A_ID(1), active, writeMask);
    }

    if (FIRE_A(2)) {
        active = 0; writeMask = 0;
        CHECK_PORT_WO(2,0,active,writeMask);
        g_model.push_req(2, A_ID(2), active, writeMask);
    }

    if (FIRE_A(3)) {
        active = 0; writeMask = 0;
        CHECK_PORT_RO(3,0,active);
        g_model.push_req(3, A_ID(3), active, writeMask);
    }

    if (FIRE_A(4)) {
        active = 0; writeMask = 0;
        CHECK_PORT_RO(4,0,active); CHECK_PORT_RO(4,1,active);
        CHECK_PORT_RO(4,2,active); CHECK_PORT_RO(4,3,active);
        CHECK_PORT_RO(4,4,active); CHECK_PORT_RO(4,5,active);
        CHECK_PORT_RO(4,6,active); CHECK_PORT_RO(4,7,active);
        g_model.push_req(4, A_ID(4), active, writeMask);
    }

    if (FIRE_A(5)) {
        active = 0; writeMask = 0;
        CHECK_PORT_WO(5,0,active,writeMask); CHECK_PORT_WO(5,1,active,writeMask);
        CHECK_PORT_WO(5,2,active,writeMask); CHECK_PORT_WO(5,3,active,writeMask);
        CHECK_PORT_WO(5,4,active,writeMask); CHECK_PORT_WO(5,5,active,writeMask);
        CHECK_PORT_WO(5,6,active,writeMask); CHECK_PORT_WO(5,7,active,writeMask);
        g_model.push_req(5, A_ID(5), active, writeMask);
    }

    if (FIRE_A(6)) {
        active = 0; writeMask = 0;
        CHECK_PORT_RO(6,0,active);
        g_model.push_req(6, A_ID(6), active, writeMask);
    }

    if (FIRE_A(7)) {
        active = 0; writeMask = 0;
        CHECK_PORT_RO(7,0,active);
        g_model.push_req(7, A_ID(7), active, writeMask);
    }

    if (FIRE_A(8)) {
        active = 0; writeMask = 0;
        CHECK_PORT_WO(8,0,active,writeMask);
        CHECK_PORT_WO(8,1,active,writeMask);
        g_model.push_req(8, A_ID(8), active, writeMask);
    }

    if (FIRE_A(9)) {
        active = 0; writeMask = 0;
        CHECK_PORT_RW(9,0,active,writeMask);
        g_model.push_req(9, A_ID(9), active, writeMask);
    }
}

static inline void monitor_resps(VPartialURAM* dut) {
    if (FIRE_D(0)) g_model.pop_resp(0, D_ID(0));
    if (FIRE_D(1)) g_model.pop_resp(1, D_ID(1));
    if (FIRE_D(2)) g_model.pop_resp(2, D_ID(2));
    if (FIRE_D(3)) g_model.pop_resp(3, D_ID(3));
    if (FIRE_D(4)) g_model.pop_resp(4, D_ID(4));
    if (FIRE_D(5)) g_model.pop_resp(5, D_ID(5));
    if (FIRE_D(6)) g_model.pop_resp(6, D_ID(6));
    if (FIRE_D(7)) g_model.pop_resp(7, D_ID(7));
    if (FIRE_D(8)) g_model.pop_resp(8, D_ID(8));
    if (FIRE_D(9)) g_model.pop_resp(9, D_ID(9));
}

static inline void monitor_handshakes(VPartialURAM* dut) {
    monitor_reqs(dut);
    monitor_resps(dut);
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



#endif
