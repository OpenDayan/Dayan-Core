# RVTNG NPU 项目文档

RVTNG 是一个基于 Chisel 6.6.0 实现的高性能神经网络处理器（NPU）项目，专为深度学习推理加速设计。

## 文档目录

- [项目概述](01-项目概述.md) - 项目简介、设计目标和应用场景
- [系统架构](02-系统架构.md) - 整体架构、模块组织和数据流
- [构建指南](03-构建指南.md) - 环境配置、编译和测试流程
- [顶层模块](04-顶层模块.md) - RVTNGTop 和指令分发机制
- [矩阵处理单元 (MAT)](05-MAT模块.md) - 矩阵运算单元详解
- [向量处理单元 (VPU)](06-VPU模块.md) - 向量处理单元详解
- [直接内存访问 (DMA)](07-DMA模块.md) - 内存控制器详解
- [统一存储 (URAM)](08-URAM模块.md) - 统一随机访问存储器设计
- [浮点数学运算](09-浮点运算模块.md) - 浮点运算和融合点积阵列
- [总线接口](10-总线接口.md) - AXI4 和 TileLink 总线接口
- [测试与仿真](11-测试与仿真.md) - 测试框架和仿真环境
- [性能分析](12-性能分析.md) - 性能指标和优化建议

## 快速开始

### 环境要求

- Scala 2.13.15
- Chisel 6.6.0
- Mill 构建工具
- Verilator 仿真器
- DRAMsim3（可选，用于内存仿真）

### 编译项目

```bash
# 生成测试 Makefile
make UnitTest.mk

# 编译项目
make -j all

# 生成 Verilog
make verilog
```

### 运行测试

```bash
# 运行所有单元测试
make -j testall

# 运行矩阵运算专项测试
make run_mattest
```

### 查看波形

推荐使用 Surfer 作为波形查看器：

```bash
# 启动 Surfer 服务端
make -j surver_FP8BF16FusedDPUnit

# 客户端连接
surfer http://127.0.0.1:4000/00000000
```

## 项目特点

- **高性能**: 理论峰值性能 8-TFlops/GHz/Core
- **多引擎**: 集成矩阵运算单元(MAT)、向量处理单元(VPU)和直接内存访问(DMA)
- **灵活存储**: 采用 URAM 作为统一存储，支持多端口访问
- **标准接口**: 支持 AXI4 和 TileLink 总线接口
- **可配置**: 所有模块支持参数化配置

## 技术栈

- **硬件描述语言**: Chisel 6.6.0
- **构建工具**: Mill
- **仿真器**: Verilator
- **浮点库**: Berkeley Hardfloat
- **内存仿真**: DRAMsim3

## 联系方式

如有问题或建议，请通过项目 Issues 反馈。
