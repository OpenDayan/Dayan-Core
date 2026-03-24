#include <stdlib.h>
#include <iostream>
#include <verilated.h>
#include "verilated_fst_c.h"
#include "VLoopGeneratorTestTop.h"
#include <vector>
#include <queue>
#define MAX_SIM_TIME 10000
VerilatedContext *contextp;
VLoopGeneratorTestTop *dut;
unsigned long long sim_time = 0;
unsigned int stopFlag = 0;

// 预期结果队列
std::queue<std::vector<uint32_t>> expectedAddrs;

// 计算预期地址
void generateExpectedAddresses(
    uint32_t base0, uint32_t base1,
    uint32_t dim0, uint32_t dim1, uint32_t dim2, uint32_t dim3,
    uint32_t s0_0, uint32_t s0_1, uint32_t s0_2, uint32_t s0_3,
    uint32_t s1_0, uint32_t s1_1, uint32_t s1_2, uint32_t s1_3) {

    // dims是减1后的值，实际尺寸是dim+1
    uint32_t size0 = dim0 + 1;
    uint32_t size1 = dim1 + 1;
    uint32_t size2 = dim2 + 1;
    uint32_t size3 = dim3 + 1;

    for (uint32_t d3 = 0; d3 < size3; d3++) {
        for (uint32_t d2 = 0; d2 < size2; d2++) {
            for (uint32_t d1 = 0; d1 < size1; d1++) {
                for (uint32_t d0 = 0; d0 < size0; d0++) {
                    std::vector<uint32_t> addrs(2);
                    addrs[0] = base0 + d0 * s0_0 + d1 * s0_1 + d2 * s0_2 + d3 * s0_3;
                    addrs[1] = base1 + d0 * s1_0 + d1 * s1_1 + d2 * s1_2 + d3 * s1_3;
                    expectedAddrs.push(addrs);
                }
            }
        }
    }
}

static inline void checkResult() {
    if (!expectedAddrs.empty()) {
        std::vector<uint32_t> expected = expectedAddrs.front();
        expectedAddrs.pop();

        if (dut->io_addrs_0 != expected[0]) {
            printf("MISMATCH addr0: expected=0x%08x, actual=0x%08x\n", expected[0], dut->io_addrs_0);
            stopFlag = 5;
        }
        if (dut->io_addrs_1 != expected[1]) {
            printf("MISMATCH addr1: expected=0x%08x, actual=0x%08x\n", expected[1], dut->io_addrs_1);
            stopFlag = 5;
        }

        // 检查last信号
        if (expectedAddrs.empty()) {
            if (dut->io_last != 1) {
                printf("MISMATCH last: expected=1, actual=%d\n", (int)dut->io_last);
                stopFlag = 5;
            }
        } else {
            if (dut->io_last != 0) {
                printf("MISMATCH last: expected=0, actual=%d\n", (int)dut->io_last);
                stopFlag = 5;
            }
        }
    }
}

int main(int argc, char **argv)
{
    contextp = new VerilatedContext;
    contextp->commandArgs(argc, argv);
    dut = new VLoopGeneratorTestTop;
    Verilated::traceEverOn(true);
    VerilatedFstC *m_trace = new VerilatedFstC;
    dut->trace(m_trace, 99);
    m_trace->open("wave/LoopGeneratorTestTop.fst");
    dut->clock = 0;
    dut->reset = 1;
    dut->io_inFire = 0;
    dut->io_outFire = 0;

    // 配置测试参数
    uint32_t base0 = 0x1000;
    uint32_t base1 = 0x2000;
    // dims是减1后的值
    uint32_t dim0 = 3;  // 实际4个元素
    uint32_t dim1 = 2;  // 实际3个元素
    uint32_t dim2 = 1;  // 实际2个元素
    uint32_t dim3 = 1;  // 实际2个元素
    // base0的strides
    uint32_t s0_0 = 4;
    uint32_t s0_1 = 16;
    uint32_t s0_2 = 48;
    uint32_t s0_3 = 96;
    // base1的strides
    uint32_t s1_0 = 8;
    uint32_t s1_1 = 32;
    uint32_t s1_2 = 96;
    uint32_t s1_3 = 192;

    // 生成预期结果
    generateExpectedAddresses(base0, base1, dim0, dim1, dim2, dim3,
                               s0_0, s0_1, s0_2, s0_3,
                               s1_0, s1_1, s1_2, s1_3);

    dut->eval();
    m_trace->dump(contextp->time());
    contextp->timeInc(1);

    // Reset sequence
    for (int i = 0; i < 20; i++)
    {
        dut->clock ^= 1;
        dut->eval();
        m_trace->dump(contextp->time());
        contextp->timeInc(1);
    }
    dut->reset = 0;

    // 设置输入
    dut->io_initBases_0 = base0;
    dut->io_initBases_1 = base1;
    dut->io_dims_0 = dim0;
    dut->io_dims_1 = dim1;
    dut->io_dims_2 = dim2;
    dut->io_dims_3 = dim3;
    dut->io_strides_0_0 = s0_0;
    dut->io_strides_0_1 = s0_1;
    dut->io_strides_0_2 = s0_2;
    dut->io_strides_0_3 = s0_3;
    dut->io_strides_1_0 = s1_0;
    dut->io_strides_1_1 = s1_1;
    dut->io_strides_1_2 = s1_2;
    dut->io_strides_1_3 = s1_3;

    // 发送inFire
    dut->io_inFire = 1;
    dut->clock ^= 1;
    dut->eval();
    m_trace->dump(contextp->time());
    contextp->timeInc(1);
    dut->io_inFire = 0;
    dut->clock ^= 1;
    dut->eval();
    m_trace->dump(contextp->time());
    contextp->timeInc(1);
    sim_time++;

    // 先检查第一个地址
    checkResult();

    // 开始遍历
    while (sim_time < MAX_SIM_TIME && !expectedAddrs.empty() && stopFlag == 0)
    {
        // 发出outFire来获取下一个地址
        dut->io_outFire = 1;
        dut->clock ^= 1;
        dut->eval();
        m_trace->dump(contextp->time());
        contextp->timeInc(1);

        dut->io_outFire = 0;
        dut->clock ^= 1;
        dut->eval();
        // 检查下一个地址
        checkResult();
        m_trace->dump(contextp->time());
        contextp->timeInc(1);

        sim_time++;
    }

    // 再检查一次last信号
    if (expectedAddrs.empty() && stopFlag == 0) {
        if (dut->io_last != 1) {
            printf("MISMATCH last at end: expected=1, actual=%d\n", (int)dut->io_last);
            stopFlag = 5;
        }
    }

    if(!stopFlag) {
        printf("\033[42;32mVerilator: LoopGeneratorTestTop Test PASS!\033[0m\n");
    } else {
        printf("\033[41;32mVerilator: LoopGeneratorTestTop Test FAILED!\033[0m\n");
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
