#include <stdlib.h>
#include <iostream>
#include <verilated.h>
#include "verilated_fst_c.h"
#include "VElemReduceBFAddSubArray.h"
#include <array>
#include <queue>
#include <cstring>
#include "../utils/fputils.hpp"
#define MAX_SIM_TIME 1000
VerilatedContext *contextp;
VElemReduceBFAddSubArray *dut;
unsigned long long sim_time = 0;
unsigned int stopFlag = 0;

// BF operations
enum BFOp {
    BF_ADD = 0,
    BF_SUB = 1
};

static inline float do_bf_op(float a, float b, int op) {
    a = BF16ToFP32(FP32ToBF16(a));
    b = BF16ToFP32(FP32ToBF16(b));
    switch(op) {
        case BF_ADD: return a + b;
        case BF_SUB: return a - b;
        default: return 0.0f;
    }
}

// Helper to generate random float for BF16
static inline float random_float() {
    // Generate float in range [-100.0, 100.0]
    float r = (float)rand() / RAND_MAX;
    return (r * 200.0f) - 100.0f;
}

#define CHECK_MISMATCH(i) \
    do { \
        float expected = BF16ToFP32(r[i]); \
        float actual = BF16ToFP32(dut->io_c_ ## i); \
        if (dut->io_c_ ## i != r[i]) { \
            printf("MISSMATCH " #i ": expected=0x%04x (%f), actual=0x%04x (%f)\n", \
                   r[i], expected, dut->io_c_ ## i, actual); \
        } \
    } while(0)

static inline void mainLoop()
{
    static std::queue<std::array<uint16_t, 64>> result;
    static int phase = 0;
    int current_op = rand() % 2;
    dut->io_stall = 0;
    dut->io_inValid = 1;
    dut->io_inOp = current_op;

    if(phase < 200) {
        // ACC Demo - fixed values
        dut->io_reduce = 1;

        // Test with simple floating point values
        float a_values[64] = {1.0f, 2.0f, 4.0f, 8.0f, 16.0f, 32.0f, 64.0f, 128.0f,
                               256.0f, 512.0f, 1024.0f, 2048.0f, 4096.0f, 8192.0f, 16384.0f, 32768.0f,
                               1.0f, 2.0f, 4.0f, 8.0f, 16.0f, 32.0f, 64.0f, 128.0f,
                               256.0f, 512.0f, 1024.0f, 2048.0f, 4096.0f, 8192.0f, 16384.0f, 32768.0f,
                               1.0f, 2.0f, 4.0f, 8.0f, 16.0f, 32.0f, 64.0f, 128.0f,
                               256.0f, 512.0f, 1024.0f, 2048.0f, 4096.0f, 8192.0f, 16384.0f, 32768.0f,
                               1.0f, 2.0f, 4.0f, 8.0f, 16.0f, 32.0f, 64.0f, 128.0f,
                               256.0f, 512.0f, 1024.0f, 2048.0f, 4096.0f, 8192.0f, 16384.0f, 32768.0f};
        dut->io_a_0 = FP32ToBF16(a_values[0]);
        dut->io_a_1 = FP32ToBF16(a_values[1]);
        dut->io_a_2 = FP32ToBF16(a_values[2]);
        dut->io_a_3 = FP32ToBF16(a_values[3]);
        dut->io_a_4 = FP32ToBF16(a_values[4]);
        dut->io_a_5 = FP32ToBF16(a_values[5]);
        dut->io_a_6 = FP32ToBF16(a_values[6]);
        dut->io_a_7 = FP32ToBF16(a_values[7]);
        dut->io_a_8 = FP32ToBF16(a_values[8]);
        dut->io_a_9 = FP32ToBF16(a_values[9]);
        dut->io_a_10 = FP32ToBF16(a_values[10]);
        dut->io_a_11 = FP32ToBF16(a_values[11]);
        dut->io_a_12 = FP32ToBF16(a_values[12]);
        dut->io_a_13 = FP32ToBF16(a_values[13]);
        dut->io_a_14 = FP32ToBF16(a_values[14]);
        dut->io_a_15 = FP32ToBF16(a_values[15]);
        dut->io_a_16 = FP32ToBF16(a_values[16]);
        dut->io_a_17 = FP32ToBF16(a_values[17]);
        dut->io_a_18 = FP32ToBF16(a_values[18]);
        dut->io_a_19 = FP32ToBF16(a_values[19]);
        dut->io_a_20 = FP32ToBF16(a_values[20]);
        dut->io_a_21 = FP32ToBF16(a_values[21]);
        dut->io_a_22 = FP32ToBF16(a_values[22]);
        dut->io_a_23 = FP32ToBF16(a_values[23]);
        dut->io_a_24 = FP32ToBF16(a_values[24]);
        dut->io_a_25 = FP32ToBF16(a_values[25]);
        dut->io_a_26 = FP32ToBF16(a_values[26]);
        dut->io_a_27 = FP32ToBF16(a_values[27]);
        dut->io_a_28 = FP32ToBF16(a_values[28]);
        dut->io_a_29 = FP32ToBF16(a_values[29]);
        dut->io_a_30 = FP32ToBF16(a_values[30]);
        dut->io_a_31 = FP32ToBF16(a_values[31]);
        dut->io_a_32 = FP32ToBF16(a_values[32]);
        dut->io_a_33 = FP32ToBF16(a_values[33]);
        dut->io_a_34 = FP32ToBF16(a_values[34]);
        dut->io_a_35 = FP32ToBF16(a_values[35]);
        dut->io_a_36 = FP32ToBF16(a_values[36]);
        dut->io_a_37 = FP32ToBF16(a_values[37]);
        dut->io_a_38 = FP32ToBF16(a_values[38]);
        dut->io_a_39 = FP32ToBF16(a_values[39]);
        dut->io_a_40 = FP32ToBF16(a_values[40]);
        dut->io_a_41 = FP32ToBF16(a_values[41]);
        dut->io_a_42 = FP32ToBF16(a_values[42]);
        dut->io_a_43 = FP32ToBF16(a_values[43]);
        dut->io_a_44 = FP32ToBF16(a_values[44]);
        dut->io_a_45 = FP32ToBF16(a_values[45]);
        dut->io_a_46 = FP32ToBF16(a_values[46]);
        dut->io_a_47 = FP32ToBF16(a_values[47]);
        dut->io_a_48 = FP32ToBF16(a_values[48]);
        dut->io_a_49 = FP32ToBF16(a_values[49]);
        dut->io_a_50 = FP32ToBF16(a_values[50]);
        dut->io_a_51 = FP32ToBF16(a_values[51]);
        dut->io_a_52 = FP32ToBF16(a_values[52]);
        dut->io_a_53 = FP32ToBF16(a_values[53]);
        dut->io_a_54 = FP32ToBF16(a_values[54]);
        dut->io_a_55 = FP32ToBF16(a_values[55]);
        dut->io_a_56 = FP32ToBF16(a_values[56]);
        dut->io_a_57 = FP32ToBF16(a_values[57]);
        dut->io_a_58 = FP32ToBF16(a_values[58]);
        dut->io_a_59 = FP32ToBF16(a_values[59]);
        dut->io_a_60 = FP32ToBF16(a_values[60]);
        dut->io_a_61 = FP32ToBF16(a_values[61]);
        dut->io_a_62 = FP32ToBF16(a_values[62]);
        dut->io_a_63 = FP32ToBF16(a_values[63]);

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
            dut->io_b_32 = dut->io_c_32;
            dut->io_b_33 = dut->io_c_33;
            dut->io_b_34 = dut->io_c_34;
            dut->io_b_35 = dut->io_c_35;
            dut->io_b_36 = dut->io_c_36;
            dut->io_b_37 = dut->io_c_37;
            dut->io_b_38 = dut->io_c_38;
            dut->io_b_39 = dut->io_c_39;
            dut->io_b_40 = dut->io_c_40;
            dut->io_b_41 = dut->io_c_41;
            dut->io_b_42 = dut->io_c_42;
            dut->io_b_43 = dut->io_c_43;
            dut->io_b_44 = dut->io_c_44;
            dut->io_b_45 = dut->io_c_45;
            dut->io_b_46 = dut->io_c_46;
            dut->io_b_47 = dut->io_c_47;
            dut->io_b_48 = dut->io_c_48;
            dut->io_b_49 = dut->io_c_49;
            dut->io_b_50 = dut->io_c_50;
            dut->io_b_51 = dut->io_c_51;
            dut->io_b_52 = dut->io_c_52;
            dut->io_b_53 = dut->io_c_53;
            dut->io_b_54 = dut->io_c_54;
            dut->io_b_55 = dut->io_c_55;
            dut->io_b_56 = dut->io_c_56;
            dut->io_b_57 = dut->io_c_57;
            dut->io_b_58 = dut->io_c_58;
            dut->io_b_59 = dut->io_c_59;
            dut->io_b_60 = dut->io_c_60;
            dut->io_b_61 = dut->io_c_61;
            dut->io_b_62 = dut->io_c_62;
            dut->io_b_63 = dut->io_c_63;
        } else {
            float zero = 0.0f;
            dut->io_b_0 = FP32ToBF16(zero);
            dut->io_b_1 = FP32ToBF16(zero);
            dut->io_b_2 = FP32ToBF16(zero);
            dut->io_b_3 = FP32ToBF16(zero);
            dut->io_b_4 = FP32ToBF16(zero);
            dut->io_b_5 = FP32ToBF16(zero);
            dut->io_b_6 = FP32ToBF16(zero);
            dut->io_b_7 = FP32ToBF16(zero);
            dut->io_b_8 = FP32ToBF16(zero);
            dut->io_b_9 = FP32ToBF16(zero);
            dut->io_b_10 = FP32ToBF16(zero);
            dut->io_b_11 = FP32ToBF16(zero);
            dut->io_b_12 = FP32ToBF16(zero);
            dut->io_b_13 = FP32ToBF16(zero);
            dut->io_b_14 = FP32ToBF16(zero);
            dut->io_b_15 = FP32ToBF16(zero);
            dut->io_b_16 = FP32ToBF16(zero);
            dut->io_b_17 = FP32ToBF16(zero);
            dut->io_b_18 = FP32ToBF16(zero);
            dut->io_b_19 = FP32ToBF16(zero);
            dut->io_b_20 = FP32ToBF16(zero);
            dut->io_b_21 = FP32ToBF16(zero);
            dut->io_b_22 = FP32ToBF16(zero);
            dut->io_b_23 = FP32ToBF16(zero);
            dut->io_b_24 = FP32ToBF16(zero);
            dut->io_b_25 = FP32ToBF16(zero);
            dut->io_b_26 = FP32ToBF16(zero);
            dut->io_b_27 = FP32ToBF16(zero);
            dut->io_b_28 = FP32ToBF16(zero);
            dut->io_b_29 = FP32ToBF16(zero);
            dut->io_b_30 = FP32ToBF16(zero);
            dut->io_b_31 = FP32ToBF16(zero);
            dut->io_b_32 = FP32ToBF16(zero);
            dut->io_b_33 = FP32ToBF16(zero);
            dut->io_b_34 = FP32ToBF16(zero);
            dut->io_b_35 = FP32ToBF16(zero);
            dut->io_b_36 = FP32ToBF16(zero);
            dut->io_b_37 = FP32ToBF16(zero);
            dut->io_b_38 = FP32ToBF16(zero);
            dut->io_b_39 = FP32ToBF16(zero);
            dut->io_b_40 = FP32ToBF16(zero);
            dut->io_b_41 = FP32ToBF16(zero);
            dut->io_b_42 = FP32ToBF16(zero);
            dut->io_b_43 = FP32ToBF16(zero);
            dut->io_b_44 = FP32ToBF16(zero);
            dut->io_b_45 = FP32ToBF16(zero);
            dut->io_b_46 = FP32ToBF16(zero);
            dut->io_b_47 = FP32ToBF16(zero);
            dut->io_b_48 = FP32ToBF16(zero);
            dut->io_b_49 = FP32ToBF16(zero);
            dut->io_b_50 = FP32ToBF16(zero);
            dut->io_b_51 = FP32ToBF16(zero);
            dut->io_b_52 = FP32ToBF16(zero);
            dut->io_b_53 = FP32ToBF16(zero);
            dut->io_b_54 = FP32ToBF16(zero);
            dut->io_b_55 = FP32ToBF16(zero);
            dut->io_b_56 = FP32ToBF16(zero);
            dut->io_b_57 = FP32ToBF16(zero);
            dut->io_b_58 = FP32ToBF16(zero);
            dut->io_b_59 = FP32ToBF16(zero);
            dut->io_b_60 = FP32ToBF16(zero);
            dut->io_b_61 = FP32ToBF16(zero);
            dut->io_b_62 = FP32ToBF16(zero);
            dut->io_b_63 = FP32ToBF16(zero);
        }
    } else {
        // RANDOM DEMO - random inputs and operations
        dut->io_reduce = rand() & 1;

        // Generate random float values
        float a_values[64], b_values[64];
        for(int i = 0; i < 64; i++) {
            a_values[i] = random_float();
            b_values[i] = random_float();
        }

        dut->io_a_0 = FP32ToBF16(a_values[0]);
        dut->io_a_1 = FP32ToBF16(a_values[1]);
        dut->io_a_2 = FP32ToBF16(a_values[2]);
        dut->io_a_3 = FP32ToBF16(a_values[3]);
        dut->io_a_4 = FP32ToBF16(a_values[4]);
        dut->io_a_5 = FP32ToBF16(a_values[5]);
        dut->io_a_6 = FP32ToBF16(a_values[6]);
        dut->io_a_7 = FP32ToBF16(a_values[7]);
        dut->io_a_8 = FP32ToBF16(a_values[8]);
        dut->io_a_9 = FP32ToBF16(a_values[9]);
        dut->io_a_10 = FP32ToBF16(a_values[10]);
        dut->io_a_11 = FP32ToBF16(a_values[11]);
        dut->io_a_12 = FP32ToBF16(a_values[12]);
        dut->io_a_13 = FP32ToBF16(a_values[13]);
        dut->io_a_14 = FP32ToBF16(a_values[14]);
        dut->io_a_15 = FP32ToBF16(a_values[15]);
        dut->io_a_16 = FP32ToBF16(a_values[16]);
        dut->io_a_17 = FP32ToBF16(a_values[17]);
        dut->io_a_18 = FP32ToBF16(a_values[18]);
        dut->io_a_19 = FP32ToBF16(a_values[19]);
        dut->io_a_20 = FP32ToBF16(a_values[20]);
        dut->io_a_21 = FP32ToBF16(a_values[21]);
        dut->io_a_22 = FP32ToBF16(a_values[22]);
        dut->io_a_23 = FP32ToBF16(a_values[23]);
        dut->io_a_24 = FP32ToBF16(a_values[24]);
        dut->io_a_25 = FP32ToBF16(a_values[25]);
        dut->io_a_26 = FP32ToBF16(a_values[26]);
        dut->io_a_27 = FP32ToBF16(a_values[27]);
        dut->io_a_28 = FP32ToBF16(a_values[28]);
        dut->io_a_29 = FP32ToBF16(a_values[29]);
        dut->io_a_30 = FP32ToBF16(a_values[30]);
        dut->io_a_31 = FP32ToBF16(a_values[31]);
        dut->io_a_32 = FP32ToBF16(a_values[32]);
        dut->io_a_33 = FP32ToBF16(a_values[33]);
        dut->io_a_34 = FP32ToBF16(a_values[34]);
        dut->io_a_35 = FP32ToBF16(a_values[35]);
        dut->io_a_36 = FP32ToBF16(a_values[36]);
        dut->io_a_37 = FP32ToBF16(a_values[37]);
        dut->io_a_38 = FP32ToBF16(a_values[38]);
        dut->io_a_39 = FP32ToBF16(a_values[39]);
        dut->io_a_40 = FP32ToBF16(a_values[40]);
        dut->io_a_41 = FP32ToBF16(a_values[41]);
        dut->io_a_42 = FP32ToBF16(a_values[42]);
        dut->io_a_43 = FP32ToBF16(a_values[43]);
        dut->io_a_44 = FP32ToBF16(a_values[44]);
        dut->io_a_45 = FP32ToBF16(a_values[45]);
        dut->io_a_46 = FP32ToBF16(a_values[46]);
        dut->io_a_47 = FP32ToBF16(a_values[47]);
        dut->io_a_48 = FP32ToBF16(a_values[48]);
        dut->io_a_49 = FP32ToBF16(a_values[49]);
        dut->io_a_50 = FP32ToBF16(a_values[50]);
        dut->io_a_51 = FP32ToBF16(a_values[51]);
        dut->io_a_52 = FP32ToBF16(a_values[52]);
        dut->io_a_53 = FP32ToBF16(a_values[53]);
        dut->io_a_54 = FP32ToBF16(a_values[54]);
        dut->io_a_55 = FP32ToBF16(a_values[55]);
        dut->io_a_56 = FP32ToBF16(a_values[56]);
        dut->io_a_57 = FP32ToBF16(a_values[57]);
        dut->io_a_58 = FP32ToBF16(a_values[58]);
        dut->io_a_59 = FP32ToBF16(a_values[59]);
        dut->io_a_60 = FP32ToBF16(a_values[60]);
        dut->io_a_61 = FP32ToBF16(a_values[61]);
        dut->io_a_62 = FP32ToBF16(a_values[62]);
        dut->io_a_63 = FP32ToBF16(a_values[63]);

        dut->io_b_0 = FP32ToBF16(b_values[0]);
        dut->io_b_1 = FP32ToBF16(b_values[1]);
        dut->io_b_2 = FP32ToBF16(b_values[2]);
        dut->io_b_3 = FP32ToBF16(b_values[3]);
        dut->io_b_4 = FP32ToBF16(b_values[4]);
        dut->io_b_5 = FP32ToBF16(b_values[5]);
        dut->io_b_6 = FP32ToBF16(b_values[6]);
        dut->io_b_7 = FP32ToBF16(b_values[7]);
        dut->io_b_8 = FP32ToBF16(b_values[8]);
        dut->io_b_9 = FP32ToBF16(b_values[9]);
        dut->io_b_10 = FP32ToBF16(b_values[10]);
        dut->io_b_11 = FP32ToBF16(b_values[11]);
        dut->io_b_12 = FP32ToBF16(b_values[12]);
        dut->io_b_13 = FP32ToBF16(b_values[13]);
        dut->io_b_14 = FP32ToBF16(b_values[14]);
        dut->io_b_15 = FP32ToBF16(b_values[15]);
        dut->io_b_16 = FP32ToBF16(b_values[16]);
        dut->io_b_17 = FP32ToBF16(b_values[17]);
        dut->io_b_18 = FP32ToBF16(b_values[18]);
        dut->io_b_19 = FP32ToBF16(b_values[19]);
        dut->io_b_20 = FP32ToBF16(b_values[20]);
        dut->io_b_21 = FP32ToBF16(b_values[21]);
        dut->io_b_22 = FP32ToBF16(b_values[22]);
        dut->io_b_23 = FP32ToBF16(b_values[23]);
        dut->io_b_24 = FP32ToBF16(b_values[24]);
        dut->io_b_25 = FP32ToBF16(b_values[25]);
        dut->io_b_26 = FP32ToBF16(b_values[26]);
        dut->io_b_27 = FP32ToBF16(b_values[27]);
        dut->io_b_28 = FP32ToBF16(b_values[28]);
        dut->io_b_29 = FP32ToBF16(b_values[29]);
        dut->io_b_30 = FP32ToBF16(b_values[30]);
        dut->io_b_31 = FP32ToBF16(b_values[31]);
        dut->io_b_32 = FP32ToBF16(b_values[32]);
        dut->io_b_33 = FP32ToBF16(b_values[33]);
        dut->io_b_34 = FP32ToBF16(b_values[34]);
        dut->io_b_35 = FP32ToBF16(b_values[35]);
        dut->io_b_36 = FP32ToBF16(b_values[36]);
        dut->io_b_37 = FP32ToBF16(b_values[37]);
        dut->io_b_38 = FP32ToBF16(b_values[38]);
        dut->io_b_39 = FP32ToBF16(b_values[39]);
        dut->io_b_40 = FP32ToBF16(b_values[40]);
        dut->io_b_41 = FP32ToBF16(b_values[41]);
        dut->io_b_42 = FP32ToBF16(b_values[42]);
        dut->io_b_43 = FP32ToBF16(b_values[43]);
        dut->io_b_44 = FP32ToBF16(b_values[44]);
        dut->io_b_45 = FP32ToBF16(b_values[45]);
        dut->io_b_46 = FP32ToBF16(b_values[46]);
        dut->io_b_47 = FP32ToBF16(b_values[47]);
        dut->io_b_48 = FP32ToBF16(b_values[48]);
        dut->io_b_49 = FP32ToBF16(b_values[49]);
        dut->io_b_50 = FP32ToBF16(b_values[50]);
        dut->io_b_51 = FP32ToBF16(b_values[51]);
        dut->io_b_52 = FP32ToBF16(b_values[52]);
        dut->io_b_53 = FP32ToBF16(b_values[53]);
        dut->io_b_54 = FP32ToBF16(b_values[54]);
        dut->io_b_55 = FP32ToBF16(b_values[55]);
        dut->io_b_56 = FP32ToBF16(b_values[56]);
        dut->io_b_57 = FP32ToBF16(b_values[57]);
        dut->io_b_58 = FP32ToBF16(b_values[58]);
        dut->io_b_59 = FP32ToBF16(b_values[59]);
        dut->io_b_60 = FP32ToBF16(b_values[60]);
        dut->io_b_61 = FP32ToBF16(b_values[61]);
        dut->io_b_62 = FP32ToBF16(b_values[62]);
        dut->io_b_63 = FP32ToBF16(b_values[63]);
    }
    phase++;

    int op = current_op & 0x1;
    if(dut->io_reduce) {
        std::array<uint16_t, 64> arr;
        float a0 = BF16ToFP32(dut->io_a_0);
        float a1 = BF16ToFP32(dut->io_a_1);
        float a2 = BF16ToFP32(dut->io_a_2);
        float a3 = BF16ToFP32(dut->io_a_3);
        float a4 = BF16ToFP32(dut->io_a_4);
        float a5 = BF16ToFP32(dut->io_a_5);
        float a6 = BF16ToFP32(dut->io_a_6);
        float a7 = BF16ToFP32(dut->io_a_7);
        float a8 = BF16ToFP32(dut->io_a_8);
        float a9 = BF16ToFP32(dut->io_a_9);
        float a10 = BF16ToFP32(dut->io_a_10);
        float a11 = BF16ToFP32(dut->io_a_11);
        float a12 = BF16ToFP32(dut->io_a_12);
        float a13 = BF16ToFP32(dut->io_a_13);
        float a14 = BF16ToFP32(dut->io_a_14);
        float a15 = BF16ToFP32(dut->io_a_15);
        float a16 = BF16ToFP32(dut->io_a_16);
        float a17 = BF16ToFP32(dut->io_a_17);
        float a18 = BF16ToFP32(dut->io_a_18);
        float a19 = BF16ToFP32(dut->io_a_19);
        float a20 = BF16ToFP32(dut->io_a_20);
        float a21 = BF16ToFP32(dut->io_a_21);
        float a22 = BF16ToFP32(dut->io_a_22);
        float a23 = BF16ToFP32(dut->io_a_23);
        float a24 = BF16ToFP32(dut->io_a_24);
        float a25 = BF16ToFP32(dut->io_a_25);
        float a26 = BF16ToFP32(dut->io_a_26);
        float a27 = BF16ToFP32(dut->io_a_27);
        float a28 = BF16ToFP32(dut->io_a_28);
        float a29 = BF16ToFP32(dut->io_a_29);
        float a30 = BF16ToFP32(dut->io_a_30);
        float a31 = BF16ToFP32(dut->io_a_31);
        float a32 = BF16ToFP32(dut->io_a_32);
        float a33 = BF16ToFP32(dut->io_a_33);
        float a34 = BF16ToFP32(dut->io_a_34);
        float a35 = BF16ToFP32(dut->io_a_35);
        float a36 = BF16ToFP32(dut->io_a_36);
        float a37 = BF16ToFP32(dut->io_a_37);
        float a38 = BF16ToFP32(dut->io_a_38);
        float a39 = BF16ToFP32(dut->io_a_39);
        float a40 = BF16ToFP32(dut->io_a_40);
        float a41 = BF16ToFP32(dut->io_a_41);
        float a42 = BF16ToFP32(dut->io_a_42);
        float a43 = BF16ToFP32(dut->io_a_43);
        float a44 = BF16ToFP32(dut->io_a_44);
        float a45 = BF16ToFP32(dut->io_a_45);
        float a46 = BF16ToFP32(dut->io_a_46);
        float a47 = BF16ToFP32(dut->io_a_47);
        float a48 = BF16ToFP32(dut->io_a_48);
        float a49 = BF16ToFP32(dut->io_a_49);
        float a50 = BF16ToFP32(dut->io_a_50);
        float a51 = BF16ToFP32(dut->io_a_51);
        float a52 = BF16ToFP32(dut->io_a_52);
        float a53 = BF16ToFP32(dut->io_a_53);
        float a54 = BF16ToFP32(dut->io_a_54);
        float a55 = BF16ToFP32(dut->io_a_55);
        float a56 = BF16ToFP32(dut->io_a_56);
        float a57 = BF16ToFP32(dut->io_a_57);
        float a58 = BF16ToFP32(dut->io_a_58);
        float a59 = BF16ToFP32(dut->io_a_59);
        float a60 = BF16ToFP32(dut->io_a_60);
        float a61 = BF16ToFP32(dut->io_a_61);
        float a62 = BF16ToFP32(dut->io_a_62);
        float a63 = BF16ToFP32(dut->io_a_63);
        float b0 = BF16ToFP32(dut->io_b_0);
        float b1 = BF16ToFP32(dut->io_b_1);
        float b2 = BF16ToFP32(dut->io_b_2);
        float b3 = BF16ToFP32(dut->io_b_3);
        float b4 = BF16ToFP32(dut->io_b_4);
        float b5 = BF16ToFP32(dut->io_b_5);
        float b6 = BF16ToFP32(dut->io_b_6);
        float b7 = BF16ToFP32(dut->io_b_7);
        float b8 = BF16ToFP32(dut->io_b_8);
        float b9 = BF16ToFP32(dut->io_b_9);
        float b10 = BF16ToFP32(dut->io_b_10);
        float b11 = BF16ToFP32(dut->io_b_11);
        float b12 = BF16ToFP32(dut->io_b_12);
        float b13 = BF16ToFP32(dut->io_b_13);
        float b14 = BF16ToFP32(dut->io_b_14);
        float b15 = BF16ToFP32(dut->io_b_15);
        float b16 = BF16ToFP32(dut->io_b_16);
        float b17 = BF16ToFP32(dut->io_b_17);
        float b18 = BF16ToFP32(dut->io_b_18);
        float b19 = BF16ToFP32(dut->io_b_19);
        float b20 = BF16ToFP32(dut->io_b_20);
        float b21 = BF16ToFP32(dut->io_b_21);
        float b22 = BF16ToFP32(dut->io_b_22);
        float b23 = BF16ToFP32(dut->io_b_23);
        float b24 = BF16ToFP32(dut->io_b_24);
        float b25 = BF16ToFP32(dut->io_b_25);
        float b26 = BF16ToFP32(dut->io_b_26);
        float b27 = BF16ToFP32(dut->io_b_27);
        float b28 = BF16ToFP32(dut->io_b_28);
        float b29 = BF16ToFP32(dut->io_b_29);
        float b30 = BF16ToFP32(dut->io_b_30);
        float b31 = BF16ToFP32(dut->io_b_31);
        float b32 = BF16ToFP32(dut->io_b_32);
        float b33 = BF16ToFP32(dut->io_b_33);
        float b34 = BF16ToFP32(dut->io_b_34);
        float b35 = BF16ToFP32(dut->io_b_35);
        float b36 = BF16ToFP32(dut->io_b_36);
        float b37 = BF16ToFP32(dut->io_b_37);
        float b38 = BF16ToFP32(dut->io_b_38);
        float b39 = BF16ToFP32(dut->io_b_39);
        float b40 = BF16ToFP32(dut->io_b_40);
        float b41 = BF16ToFP32(dut->io_b_41);
        float b42 = BF16ToFP32(dut->io_b_42);
        float b43 = BF16ToFP32(dut->io_b_43);
        float b44 = BF16ToFP32(dut->io_b_44);
        float b45 = BF16ToFP32(dut->io_b_45);
        float b46 = BF16ToFP32(dut->io_b_46);
        float b47 = BF16ToFP32(dut->io_b_47);
        float b48 = BF16ToFP32(dut->io_b_48);
        float b49 = BF16ToFP32(dut->io_b_49);
        float b50 = BF16ToFP32(dut->io_b_50);
        float b51 = BF16ToFP32(dut->io_b_51);
        float b52 = BF16ToFP32(dut->io_b_52);
        float b53 = BF16ToFP32(dut->io_b_53);
        float b54 = BF16ToFP32(dut->io_b_54);
        float b55 = BF16ToFP32(dut->io_b_55);
        float b56 = BF16ToFP32(dut->io_b_56);
        float b57 = BF16ToFP32(dut->io_b_57);
        float b58 = BF16ToFP32(dut->io_b_58);
        float b59 = BF16ToFP32(dut->io_b_59);
        float b60 = BF16ToFP32(dut->io_b_60);
        float b61 = BF16ToFP32(dut->io_b_61);
        float b62 = BF16ToFP32(dut->io_b_62);
        float b63 = BF16ToFP32(dut->io_b_63);

        arr[0] = FP32ToBF16(do_bf_op(a0, a1, op));
        arr[1] = FP32ToBF16(do_bf_op(a2, a3, op));
        arr[2] = FP32ToBF16(do_bf_op(a4, a5, op));
        arr[3] = FP32ToBF16(do_bf_op(a6, a7, op));
        arr[4] = FP32ToBF16(do_bf_op(a8, a9, op));
        arr[5] = FP32ToBF16(do_bf_op(a10, a11, op));
        arr[6] = FP32ToBF16(do_bf_op(a12, a13, op));
        arr[7] = FP32ToBF16(do_bf_op(a14, a15, op));
        arr[8] = FP32ToBF16(do_bf_op(a16, a17, op));
        arr[9] = FP32ToBF16(do_bf_op(a18, a19, op));
        arr[10] = FP32ToBF16(do_bf_op(a20, a21, op));
        arr[11] = FP32ToBF16(do_bf_op(a22, a23, op));
        arr[12] = FP32ToBF16(do_bf_op(a24, a25, op));
        arr[13] = FP32ToBF16(do_bf_op(a26, a27, op));
        arr[14] = FP32ToBF16(do_bf_op(a28, a29, op));
        arr[15] = FP32ToBF16(do_bf_op(a30, a31, op));
        arr[16] = FP32ToBF16(do_bf_op(a32, a33, op));
        arr[17] = FP32ToBF16(do_bf_op(a34, a35, op));
        arr[18] = FP32ToBF16(do_bf_op(a36, a37, op));
        arr[19] = FP32ToBF16(do_bf_op(a38, a39, op));
        arr[20] = FP32ToBF16(do_bf_op(a40, a41, op));
        arr[21] = FP32ToBF16(do_bf_op(a42, a43, op));
        arr[22] = FP32ToBF16(do_bf_op(a44, a45, op));
        arr[23] = FP32ToBF16(do_bf_op(a46, a47, op));
        arr[24] = FP32ToBF16(do_bf_op(a48, a49, op));
        arr[25] = FP32ToBF16(do_bf_op(a50, a51, op));
        arr[26] = FP32ToBF16(do_bf_op(a52, a53, op));
        arr[27] = FP32ToBF16(do_bf_op(a54, a55, op));
        arr[28] = FP32ToBF16(do_bf_op(a56, a57, op));
        arr[29] = FP32ToBF16(do_bf_op(a58, a59, op));
        arr[30] = FP32ToBF16(do_bf_op(a60, a61, op));
        arr[31] = FP32ToBF16(do_bf_op(a62, a63, op));
        arr[32] = FP32ToBF16(do_bf_op(b0, b1, op));
        arr[33] = FP32ToBF16(do_bf_op(b2, b3, op));
        arr[34] = FP32ToBF16(do_bf_op(b4, b5, op));
        arr[35] = FP32ToBF16(do_bf_op(b6, b7, op));
        arr[36] = FP32ToBF16(do_bf_op(b8, b9, op));
        arr[37] = FP32ToBF16(do_bf_op(b10, b11, op));
        arr[38] = FP32ToBF16(do_bf_op(b12, b13, op));
        arr[39] = FP32ToBF16(do_bf_op(b14, b15, op));
        arr[40] = FP32ToBF16(do_bf_op(b16, b17, op));
        arr[41] = FP32ToBF16(do_bf_op(b18, b19, op));
        arr[42] = FP32ToBF16(do_bf_op(b20, b21, op));
        arr[43] = FP32ToBF16(do_bf_op(b22, b23, op));
        arr[44] = FP32ToBF16(do_bf_op(b24, b25, op));
        arr[45] = FP32ToBF16(do_bf_op(b26, b27, op));
        arr[46] = FP32ToBF16(do_bf_op(b28, b29, op));
        arr[47] = FP32ToBF16(do_bf_op(b30, b31, op));
        arr[48] = FP32ToBF16(do_bf_op(b32, b33, op));
        arr[49] = FP32ToBF16(do_bf_op(b34, b35, op));
        arr[50] = FP32ToBF16(do_bf_op(b36, b37, op));
        arr[51] = FP32ToBF16(do_bf_op(b38, b39, op));
        arr[52] = FP32ToBF16(do_bf_op(b40, b41, op));
        arr[53] = FP32ToBF16(do_bf_op(b42, b43, op));
        arr[54] = FP32ToBF16(do_bf_op(b44, b45, op));
        arr[55] = FP32ToBF16(do_bf_op(b46, b47, op));
        arr[56] = FP32ToBF16(do_bf_op(b48, b49, op));
        arr[57] = FP32ToBF16(do_bf_op(b50, b51, op));
        arr[58] = FP32ToBF16(do_bf_op(b52, b53, op));
        arr[59] = FP32ToBF16(do_bf_op(b54, b55, op));
        arr[60] = FP32ToBF16(do_bf_op(b56, b57, op));
        arr[61] = FP32ToBF16(do_bf_op(b58, b59, op));
        arr[62] = FP32ToBF16(do_bf_op(b60, b61, op));
        arr[63] = FP32ToBF16(do_bf_op(b62, b63, op));
        result.push(arr);
    } else {
        std::array<uint16_t, 64> arr;
        float a0 = BF16ToFP32(dut->io_a_0);
        float a1 = BF16ToFP32(dut->io_a_1);
        float a2 = BF16ToFP32(dut->io_a_2);
        float a3 = BF16ToFP32(dut->io_a_3);
        float a4 = BF16ToFP32(dut->io_a_4);
        float a5 = BF16ToFP32(dut->io_a_5);
        float a6 = BF16ToFP32(dut->io_a_6);
        float a7 = BF16ToFP32(dut->io_a_7);
        float a8 = BF16ToFP32(dut->io_a_8);
        float a9 = BF16ToFP32(dut->io_a_9);
        float a10 = BF16ToFP32(dut->io_a_10);
        float a11 = BF16ToFP32(dut->io_a_11);
        float a12 = BF16ToFP32(dut->io_a_12);
        float a13 = BF16ToFP32(dut->io_a_13);
        float a14 = BF16ToFP32(dut->io_a_14);
        float a15 = BF16ToFP32(dut->io_a_15);
        float a16 = BF16ToFP32(dut->io_a_16);
        float a17 = BF16ToFP32(dut->io_a_17);
        float a18 = BF16ToFP32(dut->io_a_18);
        float a19 = BF16ToFP32(dut->io_a_19);
        float a20 = BF16ToFP32(dut->io_a_20);
        float a21 = BF16ToFP32(dut->io_a_21);
        float a22 = BF16ToFP32(dut->io_a_22);
        float a23 = BF16ToFP32(dut->io_a_23);
        float a24 = BF16ToFP32(dut->io_a_24);
        float a25 = BF16ToFP32(dut->io_a_25);
        float a26 = BF16ToFP32(dut->io_a_26);
        float a27 = BF16ToFP32(dut->io_a_27);
        float a28 = BF16ToFP32(dut->io_a_28);
        float a29 = BF16ToFP32(dut->io_a_29);
        float a30 = BF16ToFP32(dut->io_a_30);
        float a31 = BF16ToFP32(dut->io_a_31);
        float a32 = BF16ToFP32(dut->io_a_32);
        float a33 = BF16ToFP32(dut->io_a_33);
        float a34 = BF16ToFP32(dut->io_a_34);
        float a35 = BF16ToFP32(dut->io_a_35);
        float a36 = BF16ToFP32(dut->io_a_36);
        float a37 = BF16ToFP32(dut->io_a_37);
        float a38 = BF16ToFP32(dut->io_a_38);
        float a39 = BF16ToFP32(dut->io_a_39);
        float a40 = BF16ToFP32(dut->io_a_40);
        float a41 = BF16ToFP32(dut->io_a_41);
        float a42 = BF16ToFP32(dut->io_a_42);
        float a43 = BF16ToFP32(dut->io_a_43);
        float a44 = BF16ToFP32(dut->io_a_44);
        float a45 = BF16ToFP32(dut->io_a_45);
        float a46 = BF16ToFP32(dut->io_a_46);
        float a47 = BF16ToFP32(dut->io_a_47);
        float a48 = BF16ToFP32(dut->io_a_48);
        float a49 = BF16ToFP32(dut->io_a_49);
        float a50 = BF16ToFP32(dut->io_a_50);
        float a51 = BF16ToFP32(dut->io_a_51);
        float a52 = BF16ToFP32(dut->io_a_52);
        float a53 = BF16ToFP32(dut->io_a_53);
        float a54 = BF16ToFP32(dut->io_a_54);
        float a55 = BF16ToFP32(dut->io_a_55);
        float a56 = BF16ToFP32(dut->io_a_56);
        float a57 = BF16ToFP32(dut->io_a_57);
        float a58 = BF16ToFP32(dut->io_a_58);
        float a59 = BF16ToFP32(dut->io_a_59);
        float a60 = BF16ToFP32(dut->io_a_60);
        float a61 = BF16ToFP32(dut->io_a_61);
        float a62 = BF16ToFP32(dut->io_a_62);
        float a63 = BF16ToFP32(dut->io_a_63);
        float b0 = BF16ToFP32(dut->io_b_0);
        float b1 = BF16ToFP32(dut->io_b_1);
        float b2 = BF16ToFP32(dut->io_b_2);
        float b3 = BF16ToFP32(dut->io_b_3);
        float b4 = BF16ToFP32(dut->io_b_4);
        float b5 = BF16ToFP32(dut->io_b_5);
        float b6 = BF16ToFP32(dut->io_b_6);
        float b7 = BF16ToFP32(dut->io_b_7);
        float b8 = BF16ToFP32(dut->io_b_8);
        float b9 = BF16ToFP32(dut->io_b_9);
        float b10 = BF16ToFP32(dut->io_b_10);
        float b11 = BF16ToFP32(dut->io_b_11);
        float b12 = BF16ToFP32(dut->io_b_12);
        float b13 = BF16ToFP32(dut->io_b_13);
        float b14 = BF16ToFP32(dut->io_b_14);
        float b15 = BF16ToFP32(dut->io_b_15);
        float b16 = BF16ToFP32(dut->io_b_16);
        float b17 = BF16ToFP32(dut->io_b_17);
        float b18 = BF16ToFP32(dut->io_b_18);
        float b19 = BF16ToFP32(dut->io_b_19);
        float b20 = BF16ToFP32(dut->io_b_20);
        float b21 = BF16ToFP32(dut->io_b_21);
        float b22 = BF16ToFP32(dut->io_b_22);
        float b23 = BF16ToFP32(dut->io_b_23);
        float b24 = BF16ToFP32(dut->io_b_24);
        float b25 = BF16ToFP32(dut->io_b_25);
        float b26 = BF16ToFP32(dut->io_b_26);
        float b27 = BF16ToFP32(dut->io_b_27);
        float b28 = BF16ToFP32(dut->io_b_28);
        float b29 = BF16ToFP32(dut->io_b_29);
        float b30 = BF16ToFP32(dut->io_b_30);
        float b31 = BF16ToFP32(dut->io_b_31);
        float b32 = BF16ToFP32(dut->io_b_32);
        float b33 = BF16ToFP32(dut->io_b_33);
        float b34 = BF16ToFP32(dut->io_b_34);
        float b35 = BF16ToFP32(dut->io_b_35);
        float b36 = BF16ToFP32(dut->io_b_36);
        float b37 = BF16ToFP32(dut->io_b_37);
        float b38 = BF16ToFP32(dut->io_b_38);
        float b39 = BF16ToFP32(dut->io_b_39);
        float b40 = BF16ToFP32(dut->io_b_40);
        float b41 = BF16ToFP32(dut->io_b_41);
        float b42 = BF16ToFP32(dut->io_b_42);
        float b43 = BF16ToFP32(dut->io_b_43);
        float b44 = BF16ToFP32(dut->io_b_44);
        float b45 = BF16ToFP32(dut->io_b_45);
        float b46 = BF16ToFP32(dut->io_b_46);
        float b47 = BF16ToFP32(dut->io_b_47);
        float b48 = BF16ToFP32(dut->io_b_48);
        float b49 = BF16ToFP32(dut->io_b_49);
        float b50 = BF16ToFP32(dut->io_b_50);
        float b51 = BF16ToFP32(dut->io_b_51);
        float b52 = BF16ToFP32(dut->io_b_52);
        float b53 = BF16ToFP32(dut->io_b_53);
        float b54 = BF16ToFP32(dut->io_b_54);
        float b55 = BF16ToFP32(dut->io_b_55);
        float b56 = BF16ToFP32(dut->io_b_56);
        float b57 = BF16ToFP32(dut->io_b_57);
        float b58 = BF16ToFP32(dut->io_b_58);
        float b59 = BF16ToFP32(dut->io_b_59);
        float b60 = BF16ToFP32(dut->io_b_60);
        float b61 = BF16ToFP32(dut->io_b_61);
        float b62 = BF16ToFP32(dut->io_b_62);
        float b63 = BF16ToFP32(dut->io_b_63);

        arr[0] = FP32ToBF16(do_bf_op(a0, b0, op));
        arr[1] = FP32ToBF16(do_bf_op(a1, b1, op));
        arr[2] = FP32ToBF16(do_bf_op(a2, b2, op));
        arr[3] = FP32ToBF16(do_bf_op(a3, b3, op));
        arr[4] = FP32ToBF16(do_bf_op(a4, b4, op));
        arr[5] = FP32ToBF16(do_bf_op(a5, b5, op));
        arr[6] = FP32ToBF16(do_bf_op(a6, b6, op));
        arr[7] = FP32ToBF16(do_bf_op(a7, b7, op));
        arr[8] = FP32ToBF16(do_bf_op(a8, b8, op));
        arr[9] = FP32ToBF16(do_bf_op(a9, b9, op));
        arr[10] = FP32ToBF16(do_bf_op(a10, b10, op));
        arr[11] = FP32ToBF16(do_bf_op(a11, b11, op));
        arr[12] = FP32ToBF16(do_bf_op(a12, b12, op));
        arr[13] = FP32ToBF16(do_bf_op(a13, b13, op));
        arr[14] = FP32ToBF16(do_bf_op(a14, b14, op));
        arr[15] = FP32ToBF16(do_bf_op(a15, b15, op));
        arr[16] = FP32ToBF16(do_bf_op(a16, b16, op));
        arr[17] = FP32ToBF16(do_bf_op(a17, b17, op));
        arr[18] = FP32ToBF16(do_bf_op(a18, b18, op));
        arr[19] = FP32ToBF16(do_bf_op(a19, b19, op));
        arr[20] = FP32ToBF16(do_bf_op(a20, b20, op));
        arr[21] = FP32ToBF16(do_bf_op(a21, b21, op));
        arr[22] = FP32ToBF16(do_bf_op(a22, b22, op));
        arr[23] = FP32ToBF16(do_bf_op(a23, b23, op));
        arr[24] = FP32ToBF16(do_bf_op(a24, b24, op));
        arr[25] = FP32ToBF16(do_bf_op(a25, b25, op));
        arr[26] = FP32ToBF16(do_bf_op(a26, b26, op));
        arr[27] = FP32ToBF16(do_bf_op(a27, b27, op));
        arr[28] = FP32ToBF16(do_bf_op(a28, b28, op));
        arr[29] = FP32ToBF16(do_bf_op(a29, b29, op));
        arr[30] = FP32ToBF16(do_bf_op(a30, b30, op));
        arr[31] = FP32ToBF16(do_bf_op(a31, b31, op));
        arr[32] = FP32ToBF16(do_bf_op(a32, b32, op));
        arr[33] = FP32ToBF16(do_bf_op(a33, b33, op));
        arr[34] = FP32ToBF16(do_bf_op(a34, b34, op));
        arr[35] = FP32ToBF16(do_bf_op(a35, b35, op));
        arr[36] = FP32ToBF16(do_bf_op(a36, b36, op));
        arr[37] = FP32ToBF16(do_bf_op(a37, b37, op));
        arr[38] = FP32ToBF16(do_bf_op(a38, b38, op));
        arr[39] = FP32ToBF16(do_bf_op(a39, b39, op));
        arr[40] = FP32ToBF16(do_bf_op(a40, b40, op));
        arr[41] = FP32ToBF16(do_bf_op(a41, b41, op));
        arr[42] = FP32ToBF16(do_bf_op(a42, b42, op));
        arr[43] = FP32ToBF16(do_bf_op(a43, b43, op));
        arr[44] = FP32ToBF16(do_bf_op(a44, b44, op));
        arr[45] = FP32ToBF16(do_bf_op(a45, b45, op));
        arr[46] = FP32ToBF16(do_bf_op(a46, b46, op));
        arr[47] = FP32ToBF16(do_bf_op(a47, b47, op));
        arr[48] = FP32ToBF16(do_bf_op(a48, b48, op));
        arr[49] = FP32ToBF16(do_bf_op(a49, b49, op));
        arr[50] = FP32ToBF16(do_bf_op(a50, b50, op));
        arr[51] = FP32ToBF16(do_bf_op(a51, b51, op));
        arr[52] = FP32ToBF16(do_bf_op(a52, b52, op));
        arr[53] = FP32ToBF16(do_bf_op(a53, b53, op));
        arr[54] = FP32ToBF16(do_bf_op(a54, b54, op));
        arr[55] = FP32ToBF16(do_bf_op(a55, b55, op));
        arr[56] = FP32ToBF16(do_bf_op(a56, b56, op));
        arr[57] = FP32ToBF16(do_bf_op(a57, b57, op));
        arr[58] = FP32ToBF16(do_bf_op(a58, b58, op));
        arr[59] = FP32ToBF16(do_bf_op(a59, b59, op));
        arr[60] = FP32ToBF16(do_bf_op(a60, b60, op));
        arr[61] = FP32ToBF16(do_bf_op(a61, b61, op));
        arr[62] = FP32ToBF16(do_bf_op(a62, b62, op));
        arr[63] = FP32ToBF16(do_bf_op(a63, b63, op));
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
        CHECK_MISMATCH(32);
        CHECK_MISMATCH(33);
        CHECK_MISMATCH(34);
        CHECK_MISMATCH(35);
        CHECK_MISMATCH(36);
        CHECK_MISMATCH(37);
        CHECK_MISMATCH(38);
        CHECK_MISMATCH(39);
        CHECK_MISMATCH(40);
        CHECK_MISMATCH(41);
        CHECK_MISMATCH(42);
        CHECK_MISMATCH(43);
        CHECK_MISMATCH(44);
        CHECK_MISMATCH(45);
        CHECK_MISMATCH(46);
        CHECK_MISMATCH(47);
        CHECK_MISMATCH(48);
        CHECK_MISMATCH(49);
        CHECK_MISMATCH(50);
        CHECK_MISMATCH(51);
        CHECK_MISMATCH(52);
        CHECK_MISMATCH(53);
        CHECK_MISMATCH(54);
        CHECK_MISMATCH(55);
        CHECK_MISMATCH(56);
        CHECK_MISMATCH(57);
        CHECK_MISMATCH(58);
        CHECK_MISMATCH(59);
        CHECK_MISMATCH(60);
        CHECK_MISMATCH(61);
        CHECK_MISMATCH(62);
        CHECK_MISMATCH(63);
    }
}
int main(int argc, char **argv)
{
    contextp = new VerilatedContext;
    contextp->commandArgs(argc, argv);
    dut = new VElemReduceBFAddSubArray;
    Verilated::traceEverOn(true);
    VerilatedFstC *m_trace = new VerilatedFstC;
    dut->trace(m_trace, 99);
    m_trace->open("wave/ElemReduceBFAddSubArray.fst");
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
        printf("\033[42;32mVerilator: ElemReduceBFAddSubArray Test PASS!\033[0m\n");
    } else {
        printf("\033[41;32mVerilator: ElemReduceBFAddSubArray Test FAILED!\033[0m\n");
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
