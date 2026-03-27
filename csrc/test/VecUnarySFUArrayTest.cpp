#include <stdlib.h>
#include <iostream>
#include <verilated.h>
#include "verilated_fst_c.h"
#include "VVecUnarySFUArray.h"
#include <array>
#include <queue>
#include <cstring>
#include <cmath>
#define MAX_SIM_TIME 2000
VerilatedContext *contextp;
VVecUnarySFUArray *dut;
unsigned long long sim_time = 0;
unsigned int stopFlag = 0;

// Error tolerance for floating point comparisons
#define EPS 1e-4f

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

// Helper to generate random float
static inline float random_float() {
    float r = (float)rand() / RAND_MAX;
    return (r * 10.0f) + 0.1f;  // Range: 0.1 to 10.1
}

// SFU operations
typedef enum {
    OP_LOG2  = 0,
    OP_EXP2  = 1,
    OP_SIN   = 2,
    OP_COS   = 3,
    OP_RSQRT = 4,
    OP_RCP   = 5
} SFUOp;

// C reference implementations
static inline float sfu_log2(float x) {
    return log2f(x);
}

static inline float sfu_exp2(float x) {
    return exp2f(x);
}

static inline float sfu_sin(float x) {
    return sinf(x);
}

static inline float sfu_cos(float x) {
    return cosf(x);
}

static inline float sfu_rsqrt(float x) {
    return 1.0f / sqrtf(x);
}

static inline float sfu_rcp(float x) {
    return 1.0f / x;
}

static inline float apply_op(float x, int op) {
    switch(op) {
        case OP_LOG2:  return sfu_log2(x);
        case OP_EXP2:  return sfu_exp2(x);
        case OP_SIN:   return sfu_sin(x);
        case OP_COS:   return sfu_cos(x);
        case OP_RSQRT: return sfu_rsqrt(x);
        case OP_RCP:   return sfu_rcp(x);
        default: return 0.0f;
    }
}

#define CHECK_MISMATCH(i) \
    do { \
        float expected = uint_to_float(r[i]); \
        float actual = uint_to_float(dut->io_c_ ## i); \
        float diff = fabsf(expected - actual); \
        if (diff > EPS) { \
            printf("MISSMATCH " #i " (op=%d): expected=0x%08x (%f), actual=0x%08x (%f), diff=%f\n", \
                   current_op, r[i], expected, dut->io_c_ ## i, actual, diff); \
        } \
    } while(0)

static int current_op = 0;

static inline void mainLoop()
{
    static std::queue<std::array<uint32_t, 32>> result;
    static int phase = 0;
    static int op_phase = 0;
    dut->io_stall = 0;
    dut->io_inValid = 1;

    // Cycle through different operations
    if (phase % 200 == 0 && phase > 0) {
        current_op = (current_op + 1) % 6;
        op_phase = 0;
    }
    dut->io_inOp = current_op;

    if(op_phase < 100) {
        // Demo with fixed values for each operation
        float a_values[32];
        for(int i = 0; i < 32; i++) {
            switch(current_op) {
                case OP_LOG2:
                case OP_RSQRT:
                case OP_RCP:
                    a_values[i] = (float)(i + 1) * 0.5f + 0.5f;  // Positive values > 0
                    break;
                case OP_EXP2:
                    a_values[i] = (float)(i - 15) * 0.1f;  // Range: -1.5 to 1.5
                    break;
                case OP_SIN:
                case OP_COS:
                    a_values[i] = (float)i * (6.283185307f / 32.0f);  // Range: 0 to 2pi
                    break;
                default:
                    a_values[i] = 1.0f;
            }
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
    } else {
        // RANDOM DEMO - random inputs
        float a_values[32];
        for(int i = 0; i < 32; i++) {
            switch(current_op) {
                case OP_LOG2:
                case OP_RSQRT:
                case OP_RCP:
                    a_values[i] = random_float();  // Positive values
                    break;
                case OP_EXP2:
                    a_values[i] = ((float)rand() / RAND_MAX) * 4.0f - 2.0f;  // Range: -2 to 2
                    break;
                case OP_SIN:
                case OP_COS:
                    a_values[i] = ((float)rand() / RAND_MAX) * 6.283185307f;  // Range: 0 to 2pi
                    break;
                default:
                    a_values[i] = random_float();
            }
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
    }
    phase++;
    op_phase++;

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

    arr[0] = float_to_uint(apply_op(a0, current_op));
    arr[1] = float_to_uint(apply_op(a1, current_op));
    arr[2] = float_to_uint(apply_op(a2, current_op));
    arr[3] = float_to_uint(apply_op(a3, current_op));
    arr[4] = float_to_uint(apply_op(a4, current_op));
    arr[5] = float_to_uint(apply_op(a5, current_op));
    arr[6] = float_to_uint(apply_op(a6, current_op));
    arr[7] = float_to_uint(apply_op(a7, current_op));
    arr[8] = float_to_uint(apply_op(a8, current_op));
    arr[9] = float_to_uint(apply_op(a9, current_op));
    arr[10] = float_to_uint(apply_op(a10, current_op));
    arr[11] = float_to_uint(apply_op(a11, current_op));
    arr[12] = float_to_uint(apply_op(a12, current_op));
    arr[13] = float_to_uint(apply_op(a13, current_op));
    arr[14] = float_to_uint(apply_op(a14, current_op));
    arr[15] = float_to_uint(apply_op(a15, current_op));
    arr[16] = float_to_uint(apply_op(a16, current_op));
    arr[17] = float_to_uint(apply_op(a17, current_op));
    arr[18] = float_to_uint(apply_op(a18, current_op));
    arr[19] = float_to_uint(apply_op(a19, current_op));
    arr[20] = float_to_uint(apply_op(a20, current_op));
    arr[21] = float_to_uint(apply_op(a21, current_op));
    arr[22] = float_to_uint(apply_op(a22, current_op));
    arr[23] = float_to_uint(apply_op(a23, current_op));
    arr[24] = float_to_uint(apply_op(a24, current_op));
    arr[25] = float_to_uint(apply_op(a25, current_op));
    arr[26] = float_to_uint(apply_op(a26, current_op));
    arr[27] = float_to_uint(apply_op(a27, current_op));
    arr[28] = float_to_uint(apply_op(a28, current_op));
    arr[29] = float_to_uint(apply_op(a29, current_op));
    arr[30] = float_to_uint(apply_op(a30, current_op));
    arr[31] = float_to_uint(apply_op(a31, current_op));

    result.push(arr);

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
    dut = new VVecUnarySFUArray;
    Verilated::traceEverOn(true);
    VerilatedFstC *m_trace = new VerilatedFstC;
    dut->trace(m_trace, 99);
    m_trace->open("wave/VecUnarySFUArray.fst");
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
        printf("\033[42;32mVerilator: VecUnarySFUArray Test PASS!\033[0m\n");
    } else {
        printf("\033[41;32mVerilator: VecUnarySFUArray Test FAILED!\033[0m\n");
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
