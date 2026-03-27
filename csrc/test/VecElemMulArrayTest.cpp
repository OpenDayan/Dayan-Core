#include <stdlib.h>
#include <iostream>
#include <verilated.h>
#include "verilated_fst_c.h"
#include "VVecElemMulArray.h"
#include <array>
#include <queue>
#include <cstring>
#define MAX_SIM_TIME 1000
VerilatedContext *contextp;
VVecElemMulArray *dut;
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

// Helper to generate random float
static inline float random_float() {
    // Generate float in range [-10.0, 10.0] to avoid overflow in multiplication
    float r = (float)rand() / RAND_MAX;
    return (r * 20.0f) - 10.0f;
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
    static std::queue<std::array<uint32_t, 32>> result;
    static int phase = 0;
    int current_op = 0; // Only FP multiply supported for now
    dut->io_stall = 0;
    dut->io_inValid = 1;
    dut->io_inOp = current_op;
    dut->io_reduce = 0; // Fixed to elementwise mode, this is ignored but set to 0

    if(phase < 200) {
        // Demo with fixed values
        float a_values[32] = {1.0f, 2.0f, 3.0f, 4.0f, 5.0f, 6.0f, 7.0f, 8.0f,
                               9.0f, 10.0f, 11.0f, 12.0f, 13.0f, 14.0f, 15.0f, 16.0f,
                               17.0f, 18.0f, 19.0f, 20.0f, 21.0f, 22.0f, 23.0f, 24.0f,
                               25.0f, 26.0f, 27.0f, 28.0f, 29.0f, 30.0f, 31.0f, 32.0f};
        float b_values[32] = {2.0f, 2.0f, 2.0f, 2.0f, 2.0f, 2.0f, 2.0f, 2.0f,
                               2.0f, 2.0f, 2.0f, 2.0f, 2.0f, 2.0f, 2.0f, 2.0f,
                               2.0f, 2.0f, 2.0f, 2.0f, 2.0f, 2.0f, 2.0f, 2.0f,
                               2.0f, 2.0f, 2.0f, 2.0f, 2.0f, 2.0f, 2.0f, 2.0f};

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
    } else {
        // RANDOM DEMO - random inputs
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
    phase++;

    // Elementwise mode only - a[i] * b[i] for all i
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

    arr[0] = float_to_uint(a0 * b0);
    arr[1] = float_to_uint(a1 * b1);
    arr[2] = float_to_uint(a2 * b2);
    arr[3] = float_to_uint(a3 * b3);
    arr[4] = float_to_uint(a4 * b4);
    arr[5] = float_to_uint(a5 * b5);
    arr[6] = float_to_uint(a6 * b6);
    arr[7] = float_to_uint(a7 * b7);
    arr[8] = float_to_uint(a8 * b8);
    arr[9] = float_to_uint(a9 * b9);
    arr[10] = float_to_uint(a10 * b10);
    arr[11] = float_to_uint(a11 * b11);
    arr[12] = float_to_uint(a12 * b12);
    arr[13] = float_to_uint(a13 * b13);
    arr[14] = float_to_uint(a14 * b14);
    arr[15] = float_to_uint(a15 * b15);
    arr[16] = float_to_uint(a16 * b16);
    arr[17] = float_to_uint(a17 * b17);
    arr[18] = float_to_uint(a18 * b18);
    arr[19] = float_to_uint(a19 * b19);
    arr[20] = float_to_uint(a20 * b20);
    arr[21] = float_to_uint(a21 * b21);
    arr[22] = float_to_uint(a22 * b22);
    arr[23] = float_to_uint(a23 * b23);
    arr[24] = float_to_uint(a24 * b24);
    arr[25] = float_to_uint(a25 * b25);
    arr[26] = float_to_uint(a26 * b26);
    arr[27] = float_to_uint(a27 * b27);
    arr[28] = float_to_uint(a28 * b28);
    arr[29] = float_to_uint(a29 * b29);
    arr[30] = float_to_uint(a30 * b30);
    arr[31] = float_to_uint(a31 * b31);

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
    dut = new VVecElemMulArray;
    Verilated::traceEverOn(true);
    VerilatedFstC *m_trace = new VerilatedFstC;
    dut->trace(m_trace, 99);
    m_trace->open("wave/VecElemMulArray.fst");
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
        printf("\033[42;32mVerilator: VecElemMulArray Test PASS!\033[0m\n");
    } else {
        printf("\033[41;32mVerilator: VecElemMulArray Test FAILED!\033[0m\n");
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
