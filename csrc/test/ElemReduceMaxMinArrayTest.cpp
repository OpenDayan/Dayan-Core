#include <stdlib.h>
#include <iostream>
#include <verilated.h>
#include "verilated_fst_c.h"
#include "VElemReduceMaxMinArray.h"
#include <array>
#include <queue>
#include <cstring>
#define MAX_SIM_TIME 1000
VerilatedContext *contextp;
VElemReduceMaxMinArray *dut;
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
        } \
    } while(0)

static inline void mainLoop()
{
    static std::queue<std::array<uint32_t, 8>> result;
    static int phase = 0;
    int current_op = rand() % 2;
    dut->io_stall = 0;
    dut->io_inValid = 1;
    dut->io_inOp = current_op;

    if(phase < 200) {
        // ACC Demo - fixed values
        dut->io_reduce = 1;

        // Test with simple floating point values
        float a_values[8] = {1.0f, 2.0f, 4.0f, 8.0f, 16.0f, 32.0f, 64.0f, 128.0f};
        dut->io_a_0 = float_to_uint(a_values[0]);
        dut->io_a_1 = float_to_uint(a_values[1]);
        dut->io_a_2 = float_to_uint(a_values[2]);
        dut->io_a_3 = float_to_uint(a_values[3]);
        dut->io_a_4 = float_to_uint(a_values[4]);
        dut->io_a_5 = float_to_uint(a_values[5]);
        dut->io_a_6 = float_to_uint(a_values[6]);
        dut->io_a_7 = float_to_uint(a_values[7]);

        if(dut->io_outValid) {
            dut->io_b_0 = dut->io_c_0;
            dut->io_b_1 = dut->io_c_1;
            dut->io_b_2 = dut->io_c_2;
            dut->io_b_3 = dut->io_c_3;
            dut->io_b_4 = dut->io_c_4;
            dut->io_b_5 = dut->io_c_5;
            dut->io_b_6 = dut->io_c_6;
            dut->io_b_7 = dut->io_c_7;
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
        }
    } else {
        // RANDOM DEMO - random inputs and operations
        dut->io_reduce = rand() & 1;

        // Generate random float values
        float a_values[8], b_values[8];
        for(int i = 0; i < 8; i++) {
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

        if(dut->io_outValid && dut->io_reduce) {
            dut->io_b_0 = dut->io_c_0;
            dut->io_b_1 = dut->io_c_1;
            dut->io_b_2 = dut->io_c_2;
            dut->io_b_3 = dut->io_c_3;
            dut->io_b_4 = dut->io_c_4;
            dut->io_b_5 = dut->io_c_5;
            dut->io_b_6 = dut->io_c_6;
            dut->io_b_7 = dut->io_c_7;
        } else {
            dut->io_b_0 = float_to_uint(b_values[0]);
            dut->io_b_1 = float_to_uint(b_values[1]);
            dut->io_b_2 = float_to_uint(b_values[2]);
            dut->io_b_3 = float_to_uint(b_values[3]);
            dut->io_b_4 = float_to_uint(b_values[4]);
            dut->io_b_5 = float_to_uint(b_values[5]);
            dut->io_b_6 = float_to_uint(b_values[6]);
            dut->io_b_7 = float_to_uint(b_values[7]);
        }
    }
    phase++;

    int op = current_op & 0x1;
    if(dut->io_reduce) {
        std::array<uint32_t, 8> arr;
        float a0 = uint_to_float(dut->io_a_0);
        float a1 = uint_to_float(dut->io_a_1);
        float a2 = uint_to_float(dut->io_a_2);
        float a3 = uint_to_float(dut->io_a_3);
        float a4 = uint_to_float(dut->io_a_4);
        float a5 = uint_to_float(dut->io_a_5);
        float a6 = uint_to_float(dut->io_a_6);
        float a7 = uint_to_float(dut->io_a_7);
        float b0 = uint_to_float(dut->io_b_0);
        float b1 = uint_to_float(dut->io_b_1);
        float b2 = uint_to_float(dut->io_b_2);
        float b3 = uint_to_float(dut->io_b_3);
        float b4 = uint_to_float(dut->io_b_4);
        float b5 = uint_to_float(dut->io_b_5);
        float b6 = uint_to_float(dut->io_b_6);
        float b7 = uint_to_float(dut->io_b_7);

        arr[0] = float_to_uint(do_fp_op(a0, a1, op));
        arr[1] = float_to_uint(do_fp_op(a2, a3, op));
        arr[2] = float_to_uint(do_fp_op(a4, a5, op));
        arr[3] = float_to_uint(do_fp_op(a6, a7, op));
        arr[4] = float_to_uint(do_fp_op(b0, b1, op));
        arr[5] = float_to_uint(do_fp_op(b2, b3, op));
        arr[6] = float_to_uint(do_fp_op(b4, b5, op));
        arr[7] = float_to_uint(do_fp_op(b6, b7, op));
        result.push(arr);
    } else {
        std::array<uint32_t, 8> arr;
        float a0 = uint_to_float(dut->io_a_0);
        float a1 = uint_to_float(dut->io_a_1);
        float a2 = uint_to_float(dut->io_a_2);
        float a3 = uint_to_float(dut->io_a_3);
        float a4 = uint_to_float(dut->io_a_4);
        float a5 = uint_to_float(dut->io_a_5);
        float a6 = uint_to_float(dut->io_a_6);
        float a7 = uint_to_float(dut->io_a_7);
        float b0 = uint_to_float(dut->io_b_0);
        float b1 = uint_to_float(dut->io_b_1);
        float b2 = uint_to_float(dut->io_b_2);
        float b3 = uint_to_float(dut->io_b_3);
        float b4 = uint_to_float(dut->io_b_4);
        float b5 = uint_to_float(dut->io_b_5);
        float b6 = uint_to_float(dut->io_b_6);
        float b7 = uint_to_float(dut->io_b_7);

        arr[0] = float_to_uint(do_fp_op(a0, b0, op));
        arr[1] = float_to_uint(do_fp_op(a1, b1, op));
        arr[2] = float_to_uint(do_fp_op(a2, b2, op));
        arr[3] = float_to_uint(do_fp_op(a3, b3, op));
        arr[4] = float_to_uint(do_fp_op(a4, b4, op));
        arr[5] = float_to_uint(do_fp_op(a5, b5, op));
        arr[6] = float_to_uint(do_fp_op(a6, b6, op));
        arr[7] = float_to_uint(do_fp_op(a7, b7, op));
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
    }
}
int main(int argc, char **argv)
{
    contextp = new VerilatedContext;
    contextp->commandArgs(argc, argv);
    dut = new VElemReduceMaxMinArray;
    Verilated::traceEverOn(true);
    VerilatedFstC *m_trace = new VerilatedFstC;
    dut->trace(m_trace, 99);
    m_trace->open("wave/ElemReduceMaxMinArray.fst");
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
        printf("\033[42;32mVerilator: ElemReduceMaxMinArray Test PASS!\033[0m\n");
    } else {
        printf("\033[41;32mVerilator: ElemReduceMaxMinArray Test FAILED!\033[0m\n");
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
