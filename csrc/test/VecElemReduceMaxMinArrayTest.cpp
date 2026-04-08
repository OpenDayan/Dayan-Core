#include <stdlib.h>
#include <iostream>
#include <verilated.h>
#include "verilated_fst_c.h"
#include "VVecElemReduceMaxMinArray.h"
#include <array>
#include <queue>
#include <cstring>
#define MAX_SIM_TIME 1000
VerilatedContext *contextp;
VVecElemReduceMaxMinArray *dut;
unsigned long long sim_time = 0;
unsigned int stopFlag = 0;

// Helper functions to convert between float and uint32_t
static inline uint32_t float_to_uint(float f) {
    uint32_t u;
    memcpy(&u, &f, sizeof(u));
    return u;
}

static inline float uint_to_float(uint32_t u) {
    float f;
    memcpy(&f, &u, sizeof(f));
    return f;
}

// FP operations
enum FPOp {
    FP_MAX = 0,
    FP_MIN = 1
};

static inline float do_fp_op(float a, float b, int op) {
    switch(op) {
        case FP_MAX: return (a > b) ? a : b;
        case FP_MIN: return (a < b) ? a : b;
        default: return 0.0f;
    }
}

// Helper to generate random float
static inline float random_float() {
    // Generate float in range [-100.0, 100.0]
    float r = (float)rand() / RAND_MAX;
    return (r * 200.0f) - 100.0f;
}

#define CHECK_MISMATCH(i) \
    do { \
        float expected = uint_to_float(r[i]); \
        float actual = uint_to_float(dut->io_c_ ## i); \
        if (dut->io_c_ ## i != r[i]) { \
            printf("MISSMATCH " #i ": expected=0x%08x (%f), actual=0x%08x (%f)\n", \
                   r[i], expected, dut->io_c_ ## i, actual); \
            stopFlag = 2; \
        } \
    } while(0)

static inline void mainLoop()
{
    static std::queue<std::array<uint32_t, 32>> result;
    static int phase = 0;
    int current_op = 0;
    dut->io_stall = 0;
    dut->io_inValid = 1;
    dut->io_inOp = current_op;

    if(phase < 200) {
        // ACC Demo - fixed values
        dut->io_reduce = 1;

        // Test with simple floating point values
        float a_values[32] = {1.0f, 2.0f, 4.0f, 8.0f, 16.0f, 32.0f, 64.0f, 128.0f,
                               256.0f, 512.0f, 1024.0f, 2048.0f, 4096.0f, 8192.0f, 16384.0f, 32768.0f,
                               1.0f, 2.0f, 4.0f, 8.0f, 16.0f, 32.0f, 64.0f, 128.0f,
                               256.0f, 512.0f, 1024.0f, 2048.0f, 4096.0f, 8192.0f, 16384.0f, 32768.0f};
        dut->io_a_0 = float_to_uint(a_values[0]);
        dut->io_a_1 = float_to_uint(a_values[1]);
        dut->io_a_2 = float_to_uint(a_values[2]);
        dut->io_a_3 = float_to_uint(a_values[3]);
        dut->io_a_4 = float_to_uint(a_values[4]);
        dut->io_a_5 = float_to_uint(a_values[5]);
        dut->io_a_6 = float_to_uint(a_values[6]);
        dut->io_a_7 = float_to_uint(a_values[7]);
        dut->io_a_8 = float_to_uint(a_values[8]);
        dut->io_a_9 = float_to_uint(a_values[9]);
        dut->io_a_10 = float_to_uint(a_values[10]);
        dut->io_a_11 = float_to_uint(a_values[11]);
        dut->io_a_12 = float_to_uint(a_values[12]);
        dut->io_a_13 = float_to_uint(a_values[13]);
        dut->io_a_14 = float_to_uint(a_values[14]);
        dut->io_a_15 = float_to_uint(a_values[15]);
        dut->io_a_16 = float_to_uint(a_values[16]);
        dut->io_a_17 = float_to_uint(a_values[17]);
        dut->io_a_18 = float_to_uint(a_values[18]);
        dut->io_a_19 = float_to_uint(a_values[19]);
        dut->io_a_20 = float_to_uint(a_values[20]);
        dut->io_a_21 = float_to_uint(a_values[21]);
        dut->io_a_22 = float_to_uint(a_values[22]);
        dut->io_a_23 = float_to_uint(a_values[23]);
        dut->io_a_24 = float_to_uint(a_values[24]);
        dut->io_a_25 = float_to_uint(a_values[25]);
        dut->io_a_26 = float_to_uint(a_values[26]);
        dut->io_a_27 = float_to_uint(a_values[27]);
        dut->io_a_28 = float_to_uint(a_values[28]);
        dut->io_a_29 = float_to_uint(a_values[29]);
        dut->io_a_30 = float_to_uint(a_values[30]);
        dut->io_a_31 = float_to_uint(a_values[31]);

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
            float zero = 0.0f;
            dut->io_b_0 = float_to_uint(zero);
            dut->io_b_1 = float_to_uint(zero);
            dut->io_b_2 = float_to_uint(zero);
            dut->io_b_3 = float_to_uint(zero);
            dut->io_b_4 = float_to_uint(zero);
            dut->io_b_5 = float_to_uint(zero);
            dut->io_b_6 = float_to_uint(zero);
            dut->io_b_7 = float_to_uint(zero);
            dut->io_b_8 = float_to_uint(zero);
            dut->io_b_9 = float_to_uint(zero);
            dut->io_b_10 = float_to_uint(zero);
            dut->io_b_11 = float_to_uint(zero);
            dut->io_b_12 = float_to_uint(zero);
            dut->io_b_13 = float_to_uint(zero);
            dut->io_b_14 = float_to_uint(zero);
            dut->io_b_15 = float_to_uint(zero);
            dut->io_b_16 = float_to_uint(zero);
            dut->io_b_17 = float_to_uint(zero);
            dut->io_b_18 = float_to_uint(zero);
            dut->io_b_19 = float_to_uint(zero);
            dut->io_b_20 = float_to_uint(zero);
            dut->io_b_21 = float_to_uint(zero);
            dut->io_b_22 = float_to_uint(zero);
            dut->io_b_23 = float_to_uint(zero);
            dut->io_b_24 = float_to_uint(zero);
            dut->io_b_25 = float_to_uint(zero);
            dut->io_b_26 = float_to_uint(zero);
            dut->io_b_27 = float_to_uint(zero);
            dut->io_b_28 = float_to_uint(zero);
            dut->io_b_29 = float_to_uint(zero);
            dut->io_b_30 = float_to_uint(zero);
            dut->io_b_31 = float_to_uint(zero);
        }
    } else {
        // RANDOM DEMO - random inputs and operations
        dut->io_reduce = rand() & 1;

        // Generate random float values
        float a_values[32], b_values[32];
        for(int i = 0; i < 32; i++) {
            a_values[i] = random_float();
            b_values[i] = random_float();
        }

        dut->io_a_0 = float_to_uint(a_values[0]);
        dut->io_a_1 = float_to_uint(a_values[1]);
        dut->io_a_2 = float_to_uint(a_values[2]);
        dut->io_a_3 = float_to_uint(a_values[3]);
        dut->io_a_4 = float_to_uint(a_values[4]);
        dut->io_a_5 = float_to_uint(a_values[5]);
        dut->io_a_6 = float_to_uint(a_values[6]);
        dut->io_a_7 = float_to_uint(a_values[7]);
        dut->io_a_8 = float_to_uint(a_values[8]);
        dut->io_a_9 = float_to_uint(a_values[9]);
        dut->io_a_10 = float_to_uint(a_values[10]);
        dut->io_a_11 = float_to_uint(a_values[11]);
        dut->io_a_12 = float_to_uint(a_values[12]);
        dut->io_a_13 = float_to_uint(a_values[13]);
        dut->io_a_14 = float_to_uint(a_values[14]);
        dut->io_a_15 = float_to_uint(a_values[15]);
        dut->io_a_16 = float_to_uint(a_values[16]);
        dut->io_a_17 = float_to_uint(a_values[17]);
        dut->io_a_18 = float_to_uint(a_values[18]);
        dut->io_a_19 = float_to_uint(a_values[19]);
        dut->io_a_20 = float_to_uint(a_values[20]);
        dut->io_a_21 = float_to_uint(a_values[21]);
        dut->io_a_22 = float_to_uint(a_values[22]);
        dut->io_a_23 = float_to_uint(a_values[23]);
        dut->io_a_24 = float_to_uint(a_values[24]);
        dut->io_a_25 = float_to_uint(a_values[25]);
        dut->io_a_26 = float_to_uint(a_values[26]);
        dut->io_a_27 = float_to_uint(a_values[27]);
        dut->io_a_28 = float_to_uint(a_values[28]);
        dut->io_a_29 = float_to_uint(a_values[29]);
        dut->io_a_30 = float_to_uint(a_values[30]);
        dut->io_a_31 = float_to_uint(a_values[31]);

        if(dut->io_outValid && dut->io_reduce) {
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
            dut->io_b_0 = float_to_uint(b_values[0]);
            dut->io_b_1 = float_to_uint(b_values[1]);
            dut->io_b_2 = float_to_uint(b_values[2]);
            dut->io_b_3 = float_to_uint(b_values[3]);
            dut->io_b_4 = float_to_uint(b_values[4]);
            dut->io_b_5 = float_to_uint(b_values[5]);
            dut->io_b_6 = float_to_uint(b_values[6]);
            dut->io_b_7 = float_to_uint(b_values[7]);
            dut->io_b_8 = float_to_uint(b_values[8]);
            dut->io_b_9 = float_to_uint(b_values[9]);
            dut->io_b_10 = float_to_uint(b_values[10]);
            dut->io_b_11 = float_to_uint(b_values[11]);
            dut->io_b_12 = float_to_uint(b_values[12]);
            dut->io_b_13 = float_to_uint(b_values[13]);
            dut->io_b_14 = float_to_uint(b_values[14]);
            dut->io_b_15 = float_to_uint(b_values[15]);
            dut->io_b_16 = float_to_uint(b_values[16]);
            dut->io_b_17 = float_to_uint(b_values[17]);
            dut->io_b_18 = float_to_uint(b_values[18]);
            dut->io_b_19 = float_to_uint(b_values[19]);
            dut->io_b_20 = float_to_uint(b_values[20]);
            dut->io_b_21 = float_to_uint(b_values[21]);
            dut->io_b_22 = float_to_uint(b_values[22]);
            dut->io_b_23 = float_to_uint(b_values[23]);
            dut->io_b_24 = float_to_uint(b_values[24]);
            dut->io_b_25 = float_to_uint(b_values[25]);
            dut->io_b_26 = float_to_uint(b_values[26]);
            dut->io_b_27 = float_to_uint(b_values[27]);
            dut->io_b_28 = float_to_uint(b_values[28]);
            dut->io_b_29 = float_to_uint(b_values[29]);
            dut->io_b_30 = float_to_uint(b_values[30]);
            dut->io_b_31 = float_to_uint(b_values[31]);
        }
    }
    phase++;

    int op = current_op & 0x1;
    if(dut->io_reduce) {
        std::array<uint32_t, 32> arr;
        float a0 = uint_to_float(dut->io_a_0);
        float a1 = uint_to_float(dut->io_a_1);
        float a2 = uint_to_float(dut->io_a_2);
        float a3 = uint_to_float(dut->io_a_3);
        float a4 = uint_to_float(dut->io_a_4);
        float a5 = uint_to_float(dut->io_a_5);
        float a6 = uint_to_float(dut->io_a_6);
        float a7 = uint_to_float(dut->io_a_7);
        float a8 = uint_to_float(dut->io_a_8);
        float a9 = uint_to_float(dut->io_a_9);
        float a10 = uint_to_float(dut->io_a_10);
        float a11 = uint_to_float(dut->io_a_11);
        float a12 = uint_to_float(dut->io_a_12);
        float a13 = uint_to_float(dut->io_a_13);
        float a14 = uint_to_float(dut->io_a_14);
        float a15 = uint_to_float(dut->io_a_15);
        float a16 = uint_to_float(dut->io_a_16);
        float a17 = uint_to_float(dut->io_a_17);
        float a18 = uint_to_float(dut->io_a_18);
        float a19 = uint_to_float(dut->io_a_19);
        float a20 = uint_to_float(dut->io_a_20);
        float a21 = uint_to_float(dut->io_a_21);
        float a22 = uint_to_float(dut->io_a_22);
        float a23 = uint_to_float(dut->io_a_23);
        float a24 = uint_to_float(dut->io_a_24);
        float a25 = uint_to_float(dut->io_a_25);
        float a26 = uint_to_float(dut->io_a_26);
        float a27 = uint_to_float(dut->io_a_27);
        float a28 = uint_to_float(dut->io_a_28);
        float a29 = uint_to_float(dut->io_a_29);
        float a30 = uint_to_float(dut->io_a_30);
        float a31 = uint_to_float(dut->io_a_31);
        float b0 = uint_to_float(dut->io_b_0);
        float b1 = uint_to_float(dut->io_b_1);
        float b2 = uint_to_float(dut->io_b_2);
        float b3 = uint_to_float(dut->io_b_3);
        float b4 = uint_to_float(dut->io_b_4);
        float b5 = uint_to_float(dut->io_b_5);
        float b6 = uint_to_float(dut->io_b_6);
        float b7 = uint_to_float(dut->io_b_7);
        float b8 = uint_to_float(dut->io_b_8);
        float b9 = uint_to_float(dut->io_b_9);
        float b10 = uint_to_float(dut->io_b_10);
        float b11 = uint_to_float(dut->io_b_11);
        float b12 = uint_to_float(dut->io_b_12);
        float b13 = uint_to_float(dut->io_b_13);
        float b14 = uint_to_float(dut->io_b_14);
        float b15 = uint_to_float(dut->io_b_15);
        float b16 = uint_to_float(dut->io_b_16);
        float b17 = uint_to_float(dut->io_b_17);
        float b18 = uint_to_float(dut->io_b_18);
        float b19 = uint_to_float(dut->io_b_19);
        float b20 = uint_to_float(dut->io_b_20);
        float b21 = uint_to_float(dut->io_b_21);
        float b22 = uint_to_float(dut->io_b_22);
        float b23 = uint_to_float(dut->io_b_23);
        float b24 = uint_to_float(dut->io_b_24);
        float b25 = uint_to_float(dut->io_b_25);
        float b26 = uint_to_float(dut->io_b_26);
        float b27 = uint_to_float(dut->io_b_27);
        float b28 = uint_to_float(dut->io_b_28);
        float b29 = uint_to_float(dut->io_b_29);
        float b30 = uint_to_float(dut->io_b_30);
        float b31 = uint_to_float(dut->io_b_31);

        arr[0] = float_to_uint(do_fp_op(a0, a1, op));
        arr[1] = float_to_uint(do_fp_op(a2, a3, op));
        arr[2] = float_to_uint(do_fp_op(a4, a5, op));
        arr[3] = float_to_uint(do_fp_op(a6, a7, op));
        arr[4] = float_to_uint(do_fp_op(a8, a9, op));
        arr[5] = float_to_uint(do_fp_op(a10, a11, op));
        arr[6] = float_to_uint(do_fp_op(a12, a13, op));
        arr[7] = float_to_uint(do_fp_op(a14, a15, op));
        arr[8] = float_to_uint(do_fp_op(a16, a17, op));
        arr[9] = float_to_uint(do_fp_op(a18, a19, op));
        arr[10] = float_to_uint(do_fp_op(a20, a21, op));
        arr[11] = float_to_uint(do_fp_op(a22, a23, op));
        arr[12] = float_to_uint(do_fp_op(a24, a25, op));
        arr[13] = float_to_uint(do_fp_op(a26, a27, op));
        arr[14] = float_to_uint(do_fp_op(a28, a29, op));
        arr[15] = float_to_uint(do_fp_op(a30, a31, op));
        arr[16] = float_to_uint(do_fp_op(b0, b1, op));
        arr[17] = float_to_uint(do_fp_op(b2, b3, op));
        arr[18] = float_to_uint(do_fp_op(b4, b5, op));
        arr[19] = float_to_uint(do_fp_op(b6, b7, op));
        arr[20] = float_to_uint(do_fp_op(b8, b9, op));
        arr[21] = float_to_uint(do_fp_op(b10, b11, op));
        arr[22] = float_to_uint(do_fp_op(b12, b13, op));
        arr[23] = float_to_uint(do_fp_op(b14, b15, op));
        arr[24] = float_to_uint(do_fp_op(b16, b17, op));
        arr[25] = float_to_uint(do_fp_op(b18, b19, op));
        arr[26] = float_to_uint(do_fp_op(b20, b21, op));
        arr[27] = float_to_uint(do_fp_op(b22, b23, op));
        arr[28] = float_to_uint(do_fp_op(b24, b25, op));
        arr[29] = float_to_uint(do_fp_op(b26, b27, op));
        arr[30] = float_to_uint(do_fp_op(b28, b29, op));
        arr[31] = float_to_uint(do_fp_op(b30, b31, op));
        result.push(arr);
    } else {
        std::array<uint32_t, 32> arr;
        float a0 = uint_to_float(dut->io_a_0);
        float a1 = uint_to_float(dut->io_a_1);
        float a2 = uint_to_float(dut->io_a_2);
        float a3 = uint_to_float(dut->io_a_3);
        float a4 = uint_to_float(dut->io_a_4);
        float a5 = uint_to_float(dut->io_a_5);
        float a6 = uint_to_float(dut->io_a_6);
        float a7 = uint_to_float(dut->io_a_7);
        float a8 = uint_to_float(dut->io_a_8);
        float a9 = uint_to_float(dut->io_a_9);
        float a10 = uint_to_float(dut->io_a_10);
        float a11 = uint_to_float(dut->io_a_11);
        float a12 = uint_to_float(dut->io_a_12);
        float a13 = uint_to_float(dut->io_a_13);
        float a14 = uint_to_float(dut->io_a_14);
        float a15 = uint_to_float(dut->io_a_15);
        float a16 = uint_to_float(dut->io_a_16);
        float a17 = uint_to_float(dut->io_a_17);
        float a18 = uint_to_float(dut->io_a_18);
        float a19 = uint_to_float(dut->io_a_19);
        float a20 = uint_to_float(dut->io_a_20);
        float a21 = uint_to_float(dut->io_a_21);
        float a22 = uint_to_float(dut->io_a_22);
        float a23 = uint_to_float(dut->io_a_23);
        float a24 = uint_to_float(dut->io_a_24);
        float a25 = uint_to_float(dut->io_a_25);
        float a26 = uint_to_float(dut->io_a_26);
        float a27 = uint_to_float(dut->io_a_27);
        float a28 = uint_to_float(dut->io_a_28);
        float a29 = uint_to_float(dut->io_a_29);
        float a30 = uint_to_float(dut->io_a_30);
        float a31 = uint_to_float(dut->io_a_31);
        float b0 = uint_to_float(dut->io_b_0);
        float b1 = uint_to_float(dut->io_b_1);
        float b2 = uint_to_float(dut->io_b_2);
        float b3 = uint_to_float(dut->io_b_3);
        float b4 = uint_to_float(dut->io_b_4);
        float b5 = uint_to_float(dut->io_b_5);
        float b6 = uint_to_float(dut->io_b_6);
        float b7 = uint_to_float(dut->io_b_7);
        float b8 = uint_to_float(dut->io_b_8);
        float b9 = uint_to_float(dut->io_b_9);
        float b10 = uint_to_float(dut->io_b_10);
        float b11 = uint_to_float(dut->io_b_11);
        float b12 = uint_to_float(dut->io_b_12);
        float b13 = uint_to_float(dut->io_b_13);
        float b14 = uint_to_float(dut->io_b_14);
        float b15 = uint_to_float(dut->io_b_15);
        float b16 = uint_to_float(dut->io_b_16);
        float b17 = uint_to_float(dut->io_b_17);
        float b18 = uint_to_float(dut->io_b_18);
        float b19 = uint_to_float(dut->io_b_19);
        float b20 = uint_to_float(dut->io_b_20);
        float b21 = uint_to_float(dut->io_b_21);
        float b22 = uint_to_float(dut->io_b_22);
        float b23 = uint_to_float(dut->io_b_23);
        float b24 = uint_to_float(dut->io_b_24);
        float b25 = uint_to_float(dut->io_b_25);
        float b26 = uint_to_float(dut->io_b_26);
        float b27 = uint_to_float(dut->io_b_27);
        float b28 = uint_to_float(dut->io_b_28);
        float b29 = uint_to_float(dut->io_b_29);
        float b30 = uint_to_float(dut->io_b_30);
        float b31 = uint_to_float(dut->io_b_31);

        arr[0] = float_to_uint(do_fp_op(a0, b0, op));
        arr[1] = float_to_uint(do_fp_op(a1, b1, op));
        arr[2] = float_to_uint(do_fp_op(a2, b2, op));
        arr[3] = float_to_uint(do_fp_op(a3, b3, op));
        arr[4] = float_to_uint(do_fp_op(a4, b4, op));
        arr[5] = float_to_uint(do_fp_op(a5, b5, op));
        arr[6] = float_to_uint(do_fp_op(a6, b6, op));
        arr[7] = float_to_uint(do_fp_op(a7, b7, op));
        arr[8] = float_to_uint(do_fp_op(a8, b8, op));
        arr[9] = float_to_uint(do_fp_op(a9, b9, op));
        arr[10] = float_to_uint(do_fp_op(a10, b10, op));
        arr[11] = float_to_uint(do_fp_op(a11, b11, op));
        arr[12] = float_to_uint(do_fp_op(a12, b12, op));
        arr[13] = float_to_uint(do_fp_op(a13, b13, op));
        arr[14] = float_to_uint(do_fp_op(a14, b14, op));
        arr[15] = float_to_uint(do_fp_op(a15, b15, op));
        arr[16] = float_to_uint(do_fp_op(a16, b16, op));
        arr[17] = float_to_uint(do_fp_op(a17, b17, op));
        arr[18] = float_to_uint(do_fp_op(a18, b18, op));
        arr[19] = float_to_uint(do_fp_op(a19, b19, op));
        arr[20] = float_to_uint(do_fp_op(a20, b20, op));
        arr[21] = float_to_uint(do_fp_op(a21, b21, op));
        arr[22] = float_to_uint(do_fp_op(a22, b22, op));
        arr[23] = float_to_uint(do_fp_op(a23, b23, op));
        arr[24] = float_to_uint(do_fp_op(a24, b24, op));
        arr[25] = float_to_uint(do_fp_op(a25, b25, op));
        arr[26] = float_to_uint(do_fp_op(a26, b26, op));
        arr[27] = float_to_uint(do_fp_op(a27, b27, op));
        arr[28] = float_to_uint(do_fp_op(a28, b28, op));
        arr[29] = float_to_uint(do_fp_op(a29, b29, op));
        arr[30] = float_to_uint(do_fp_op(a30, b30, op));
        arr[31] = float_to_uint(do_fp_op(a31, b31, op));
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
    dut = new VVecElemReduceMaxMinArray;
    Verilated::traceEverOn(true);
    VerilatedFstC *m_trace = new VerilatedFstC;
    dut->trace(m_trace, 99);
    m_trace->open("wave/VecElemReduceMaxMinArray.fst");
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
        printf("\033[42;32mVerilator: VecElemReduceMaxMinArray Test PASS!\033[0m\n");
    } else {
        printf("\033[41;32mVerilator: VecElemReduceMaxMinArray Test FAILED!\033[0m\n");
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
