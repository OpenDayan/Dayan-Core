# RVTNG NPU 项目文档

RISC-V Tensor accelerator - 基于 Chisel 6.6.0

## 文档目录

### 02-顶层架构
- [项目概述](02-顶层架构/01-项目概述.md)
- [系统架构](02-顶层架构/02-系统架构.md)
- [顶层模块](02-顶层架构/03-顶层模块.md)
- [中断机制](02-顶层架构/05-中断机制.md)

### 03-URAM模块
- [URAM模块](03-URAM模块/01-URAM模块.md)

### 04-MAT模块
- [MAT模块](04-MAT模块/01-MAT模块.md)
- [浮点运算模块](04-MAT模块/02-浮点运算模块.md)

### 05-VPU模块
- [Vec模块](05-VPU模块/01-VPU模块.md)

### 06-DMA模块
- [DMA模块](06-DMA模块/01-DMA模块.md)

### 07-总线接口
- [总线接口](07-总线接口/01-总线接口.md)

## 项目结构

```
src/main/scala/rvtng/
├── top/         ✅ 顶层
├── neomat/      ✅ 矩阵处理 (用)
├── neovec/      ✅ 向量处理 (用)
├── neouram/     ✅ URAM (PartialURAM)
├── uram/        ⚠️  传统 URAM (保留中，逐步废弃)
├── vpu/         ❌ 旧版 VPU (已废弃)
├── vec/         ❌ 旧版 VEC (已废弃)
├── mat/         ❌ 旧版 MAT (已废弃)
├── dma/         ✅ DMA 控制器
├── fpmath/      ✅ 浮点运算
├── rf/          ✅ 寄存器文件
├── sfu/         ✅ 特殊函数单元
└── utils/       ✅ 工具函数
```

## 核心接口

```scala
class TensorInst extends Bundle {
  val instWord = UInt(64.W)
  val rs1Data = UInt(64.W)
  val rs2Data = UInt(64.W)
  val rdData = UInt(64.W)
}
```

## 依赖

- Chisel 6.6.0
- Scala 2.13.15
- Mill
- Verilator
