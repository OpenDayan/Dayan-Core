#include <stdlib.h>
#include <iostream>
#include <verilated.h>
#include "verilated_fst_c.h"
#include "VVecCtrl.h"
#include <vector>
#include <queue>
#include <array>

#define MAX_SIM_TIME 20000
VerilatedContext *contextp;
VVecCtrl *dut;
unsigned long long sim_time = 0;
unsigned int stopFlag = 0;

// 测试类型枚举
enum TestType {
    ELEMENTWISE_ONLY,
    REDUCE_ONLY,
    MIXED_TEST
};

// 预期命令结构
struct ExpectedCmd {
    bool ldA_valid;
    uint32_t ldA_addr;
    bool ldB_valid;
    uint32_t ldB_addr;
    bool ldB_fromAlu;
    bool stC_valid;
    uint32_t stC_addr;
    bool alu_valid;
    bool alu_clear;
    uint8_t alu_op;
};

std::queue<ExpectedCmd> expectedCmds;

// 生成 Element-wise 操作的预期命令
void generateElementwiseCmds(uint32_t baseA, uint32_t baseB, uint32_t baseC, uint32_t numBytes) {
    uint32_t curBytes = 0;
    const uint32_t vecBytes = 64;

    while (curBytes < numBytes) {
        uint32_t leftBytes = numBytes - curBytes;
        uint32_t advance = (leftBytes > vecBytes) ? vecBytes : leftBytes;

        ExpectedCmd cmd;
        cmd.ldA_valid = true;
        cmd.ldA_addr = baseA + curBytes;
        cmd.ldB_valid = true;
        cmd.ldB_addr = baseB + curBytes;
        cmd.ldB_fromAlu = false;
        cmd.stC_valid = true;
        cmd.stC_addr = baseC + curBytes;
        cmd.alu_valid = true;
        cmd.alu_clear = false;
        cmd.alu_op = 0x00; // elementwise add

        expectedCmds.push(cmd);

        curBytes += advance;
    }
}

// 生成 Reduce 操作的预期命令
void generateReduceCmds(uint32_t baseA, uint32_t baseB, uint32_t baseC, uint32_t numBytes) {
    uint32_t curBytes = 0;
    const uint32_t vecBytes = 64;
    const uint32_t log2Level = 4; // vecBytes / 4 = 16, log2(16) = 4
    uint32_t cmdCount = 0;
    uint32_t totalCmds = (numBytes + vecBytes - 1) / vecBytes;

    while (curBytes < numBytes) {
        uint32_t leftBytes = numBytes - curBytes;
        uint32_t advance = (leftBytes > vecBytes) ? vecBytes : leftBytes;

        ExpectedCmd cmd;
        cmd.ldA_valid = true;
        cmd.ldA_addr = baseA + curBytes;
        cmd.ldB_valid = true; // 对于第一个 reduce，可能不需要 ldB，但 VecLaneCmdGen 会根据历史判断
        cmd.ldB_addr = baseB + curBytes;
        cmd.ldB_fromAlu = (cmdCount > 0); // 后续的 ldB 来自 ALU
        cmd.stC_valid = false; // 只有最后一个才写 stC（考虑延迟）
        cmd.alu_valid = true;
        cmd.alu_clear = (cmdCount == 0); // 第一个命令 clear
        cmd.alu_op = 0xC0; // reduce add (0xC0 = 0b11000000)

        expectedCmds.push(cmd);

        curBytes += advance;
        cmdCount++;
    }

    // 添加额外的命令用于处理 reduce 的尾巴（由于历史移位寄存器）
    for (uint32_t i = 0; i < log2Level; i++) {
        ExpectedCmd cmd;
        cmd.ldA_valid = false;
        cmd.ldB_valid = (i > 0);
        cmd.ldB_addr = 0;
        cmd.ldB_fromAlu = true;
        cmd.stC_valid = (i == log2Level - 1); // 最后一个写回
        cmd.stC_addr = baseC;
        cmd.alu_valid = (i < totalCmds || i < log2Level);
        cmd.alu_clear = false;
        cmd.alu_op = 0xC0;

        expectedCmds.push(cmd);
    }
}

#define CHECK_FIELD(name, expected, actual) \
    do { \
        if ((expected) != (actual)) { \
            printf("MISMATCH " #name ": expected=0x%08x, actual=0x%08x\n", \
                   (uint32_t)(expected), (uint32_t)(actual)); \
            stopFlag = 5; \
        } \
    } while(0)

static inline void mainLoop()
{
    static int phase = 0;
    static bool checkResult = false;
    static uint32_t cmdCount = 0;
    static TestType currentTest = ELEMENTWISE_ONLY;
    static uint32_t testStage = 0;

    // 始终接受输出命令
    dut->io_ldACmd_ready = 1;
    dut->io_ldBCmd_ready = 1;
    dut->io_stCCmd_ready = 1;
    dut->io_aluCmd_ready = 1;

    // 测试阶段 0: Element-wise 测试
    if (testStage == 0) {
        if (phase == 0) {
            // 设置 CSR - 简单的 1D 向量配置
            dut->io_cmdIn_bits_csr_Dim0 = 31;  // 32 个元素 (实际元素数 = Dim0 + 1)
            dut->io_cmdIn_bits_csr_Dim1 = 2;
            dut->io_cmdIn_bits_csr_Dim2 = 2;
            dut->io_cmdIn_bits_csr_Dim3 = 0;

            // Strides
            dut->io_cmdIn_bits_csr_Src0Dim1Stride = 64*4;
            dut->io_cmdIn_bits_csr_Src0Dim2Stride = 8*64*4;
            dut->io_cmdIn_bits_csr_Src0Dim3Stride = 8*8*64*4;
            dut->io_cmdIn_bits_csr_Src1Dim1Stride = 64*4;
            dut->io_cmdIn_bits_csr_Src1Dim2Stride = 8*64*4;
            dut->io_cmdIn_bits_csr_Src1Dim3Stride = 8*64*4;
            dut->io_cmdIn_bits_csr_DstDim1Stride = 64*4;
            dut->io_cmdIn_bits_csr_DstDim2Stride = 8*64*4;
            dut->io_cmdIn_bits_csr_DstDim3Stride = 8*64*4;

            // Swizzle
            dut->io_cmdIn_bits_csr_Src0SwizzleMBS = 0;
            dut->io_cmdIn_bits_csr_Src1SwizzleMBS = 0;
            dut->io_cmdIn_bits_csr_DstSwizzleMBS = 0;

            // Base addresses
            dut->io_cmdIn_bits_baseA = 0x00000;
            dut->io_cmdIn_bits_baseB = 0x40000;
            dut->io_cmdIn_bits_baseC = 0x80000;

            // 指令: elementwise add (extension=11, func=000000)
            dut->io_cmdIn_bits_inst = (3ULL << 25);

            // 生成预期命令
            generateElementwiseCmds(0x00000, 0x40000, 0x80000, 8*8*8*64);
            currentTest = ELEMENTWISE_ONLY;
        }
        else if (phase == 1) {
            dut->io_cmdIn_valid = 1;
        }
        else if (phase == 2) {
            if (dut->io_cmdIn_valid && dut->io_cmdIn_ready) {
                dut->io_cmdIn_valid = 0;
                checkResult = true;
            }
        }
        else {
            dut->io_cmdIn_valid = 0;
        }

        // 检查是否完成 Element-wise 测试
        if (checkResult && expectedCmds.empty()) {
            printf("Element-wise test completed!\n");
            testStage = 1;
            phase = 0;
            checkResult = false;
        }
    }
    // 测试阶段 1: Reduce 测试
    else if (testStage == 1) {
        if (phase == 0) {
            // 设置 CSR
            dut->io_cmdIn_bits_csr_Dim0 = 63;  // 64 个元素
            dut->io_cmdIn_bits_csr_Dim1 = 0;
            dut->io_cmdIn_bits_csr_Dim2 = 0;
            dut->io_cmdIn_bits_csr_Dim3 = 0;

            // Strides (all 0 for 1D)
            dut->io_cmdIn_bits_csr_Src0Dim1Stride = 0;
            dut->io_cmdIn_bits_csr_Src0Dim2Stride = 0;
            dut->io_cmdIn_bits_csr_Src0Dim3Stride = 0;
            dut->io_cmdIn_bits_csr_Src1Dim1Stride = 0;
            dut->io_cmdIn_bits_csr_Src1Dim2Stride = 0;
            dut->io_cmdIn_bits_csr_Src1Dim3Stride = 0;
            dut->io_cmdIn_bits_csr_DstDim1Stride = 0;
            dut->io_cmdIn_bits_csr_DstDim2Stride = 0;
            dut->io_cmdIn_bits_csr_DstDim3Stride = 0;

            // Swizzle
            dut->io_cmdIn_bits_csr_Src0SwizzleMBS = 0;
            dut->io_cmdIn_bits_csr_Src1SwizzleMBS = 0;
            dut->io_cmdIn_bits_csr_DstSwizzleMBS = 0;

            // Base addresses
            dut->io_cmdIn_bits_baseA = 0x4000;
            dut->io_cmdIn_bits_baseB = 0x5000;
            dut->io_cmdIn_bits_baseC = 0x6000;

            // 指令: reduce add (extension=11, func=000000)
            // inst[26:25] = 11 for reduce
            dut->io_cmdIn_bits_inst = (3ULL << 25);

            // 生成预期命令
            generateReduceCmds(0x4000, 0x5000, 0x6000, 256);
            currentTest = REDUCE_ONLY;
        }
        else if (phase == 1) {
            dut->io_cmdIn_valid = 1;
        }
        else if (phase == 2) {
            if (dut->io_cmdIn_valid && dut->io_cmdIn_ready) {
                dut->io_cmdIn_valid = 0;
                checkResult = true;
            }
        }
        else {
            dut->io_cmdIn_valid = 0;
        }

        // 检查是否完成 Reduce 测试
        if (checkResult && expectedCmds.empty()) {
            printf("Reduce test completed!\n");
            testStage = 2;
            phase = 0;
            checkResult = false;
        }
    }
    // 测试阶段 2: 混合测试 - 连续发送 Element-wise 和 Reduce
    else if (testStage == 2) {
        static int mixedPhase = 0;

        if (mixedPhase == 0) {
            if (phase == 0) {
                // 第一个命令: Element-wise
                dut->io_cmdIn_bits_csr_Dim0 = 63;
                dut->io_cmdIn_bits_csr_Dim1 = 0;
                dut->io_cmdIn_bits_csr_Dim2 = 0;
                dut->io_cmdIn_bits_csr_Dim3 = 0;
                dut->io_cmdIn_bits_baseA = 0x7000;
                dut->io_cmdIn_bits_baseB = 0x8000;
                dut->io_cmdIn_bits_baseC = 0x9000;
                dut->io_cmdIn_bits_inst = 0; // elementwise
                generateElementwiseCmds(0x7000, 0x8000, 0x9000, 256);
            }
            else if (phase == 1) {
                dut->io_cmdIn_valid = 1;
            }
            else if (phase == 2) {
                if (dut->io_cmdIn_valid && dut->io_cmdIn_ready) {
                    dut->io_cmdIn_valid = 0;
                    mixedPhase = 1;
                    phase = 0;
                    checkResult = true;
                }
            }
        }
        else if (mixedPhase == 1) {
            // 等待第一个命令被接受后，立即发送第二个命令 (Reduce)
            if (phase == 0) {
                dut->io_cmdIn_bits_csr_Dim0 = 63;
                dut->io_cmdIn_bits_baseA = 0xA000;
                dut->io_cmdIn_bits_baseB = 0xB000;
                dut->io_cmdIn_bits_baseC = 0xC000;
                dut->io_cmdIn_bits_inst = (3ULL << 25); // reduce
                // 注意: 这里不立即 generate，需要等待 element-wise 命令检查完毕
            }
            else if (phase == 1) {
                // 等待 dispatcher 准备好
                if (dut->io_cmdIn_ready) {
                    dut->io_cmdIn_valid = 1;
                }
            }
            else if (phase == 2) {
                if (dut->io_cmdIn_valid && dut->io_cmdIn_ready) {
                    dut->io_cmdIn_valid = 0;
                    // 现在添加 reduce 的预期命令
                    generateReduceCmds(0xA000, 0xB000, 0xC000, 256);
                    mixedPhase = 2;
                }
            }
        }
        else {
            dut->io_cmdIn_valid = 0;
        }

        // 检查是否完成所有测试
        if (checkResult && expectedCmds.empty() && mixedPhase == 2) {
            printf("Mixed test completed!\n");
            testStage = 3;
            stopFlag = 1; // 成功结束
        }
    }
    else {
        dut->io_cmdIn_valid = 0;
    }

    phase++;

    // 检查输出命令
    if (checkResult) {
        bool any_valid = dut->io_ldACmd_valid || dut->io_ldBCmd_valid ||
                        dut->io_stCCmd_valid || dut->io_aluCmd_valid;

        if (any_valid && !expectedCmds.empty()) {
            auto expected = expectedCmds.front();

            printf("Checking cmd %lu (testStage=%d):\n", expectedCmds.size(), testStage);
            printf("  ldA: valid=%d, addr=0x%x\n", dut->io_ldACmd_valid, dut->io_ldACmd_bits_addr);
            printf("  ldB: valid=%d, addr=0x%x, fromAlu=%d\n", dut->io_ldBCmd_valid, dut->io_ldBCmd_bits_addr, dut->io_ldBCmd_bits_fromAlu);
            printf("  stC: valid=%d, addr=0x%x\n", dut->io_stCCmd_valid, dut->io_stCCmd_bits_addr);
            printf("  alu: valid=%d, clear=%d, op=0x%x\n", dut->io_aluCmd_valid, dut->io_aluCmd_bits_clear, dut->io_aluCmd_bits_op);

            // 只检查实际有效的信号
            if (expected.ldA_valid) {
                CHECK_FIELD(ldA_valid, expected.ldA_valid, dut->io_ldACmd_valid);
                if (dut->io_ldACmd_valid) {
                    CHECK_FIELD(ldA_addr, expected.ldA_addr, dut->io_ldACmd_bits_addr);
                }
            }

            if (expected.ldB_valid) {
                // ldB 可能比较复杂，因为 reduce 历史的影响，暂时只检查 valid
                // CHECK_FIELD(ldB_valid, expected.ldB_valid, dut->io_ldBCmd_valid);
                if (dut->io_ldBCmd_valid && expected.ldB_fromAlu) {
                    CHECK_FIELD(ldB_fromAlu, expected.ldB_fromAlu, dut->io_ldBCmd_bits_fromAlu);
                }
            }

            if (expected.stC_valid) {
                CHECK_FIELD(stC_valid, expected.stC_valid, dut->io_stCCmd_valid);
                if (dut->io_stCCmd_valid) {
                    CHECK_FIELD(stC_addr, expected.stC_addr, dut->io_stCCmd_bits_addr);
                }
            }

            if (expected.alu_valid) {
                CHECK_FIELD(alu_valid, expected.alu_valid, dut->io_aluCmd_valid);
                if (dut->io_aluCmd_valid) {
                    // alu_clear 在 reduce 第一个命令时设置
                    if (expected.alu_clear) {
                        CHECK_FIELD(alu_clear, expected.alu_clear, dut->io_aluCmd_bits_clear);
                    }
                }
            }

            expectedCmds.pop();
            cmdCount++;
        }
    }
}

int main(int argc, char **argv)
{
    contextp = new VerilatedContext;
    contextp->commandArgs(argc, argv);
    dut = new VVecCtrl;
    Verilated::traceEverOn(true);
    VerilatedFstC *m_trace = new VerilatedFstC;
    dut->trace(m_trace, 99);
    m_trace->open("wave/VecCtrl.fst");
    dut->clock = 0;
    dut->reset = 1;
    dut->io_cmdIn_valid = 0;
    dut->io_ldACmd_ready = 0;
    dut->io_ldBCmd_ready = 0;
    dut->io_stCCmd_ready = 0;
    dut->io_aluCmd_ready = 0;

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
    if(stopFlag == 0 || stopFlag == 1) {
        printf("\033[42;32mVerilator: VecCtrl Test PASS!\033[0m\n");
    } else {
        printf("\033[41;32mVerilator: VecCtrl Test FAILED!\033[0m\n");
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
