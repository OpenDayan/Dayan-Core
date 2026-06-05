# Im2Col 硬件单元设计文档

## 1. 概述

本文档描述了一个专用硬件单元，用于加速 im2col（image to column）算法，该算法将卷积运算转换为矩阵乘法，以便利用现有的矩阵乘法单元（neomat/MatTop）进行高效计算。

### 1.1 设计目标

- 支持常见图像输入及中间层卷积处理
- 使用片上 URAM 作为输入输出数据存储器
- 高吞吐量：每周期最多 32 个 URAM 读/写请求
- URAM 访存对齐到 8B
- 与现有矩阵乘法单元无缝集成
- 支持 FP8 和 BF16 数据类型

### 1.2 核心概念

Im2col 将卷积核的滑动窗口操作转换为矩阵乘法：
- 输入特征图 (N, H, W, C) → 列矩阵 (N, OH*OW, KH*KW*C)
- 卷积核 (KH, KW, C, F) → 权重矩阵 (KH*KW*C, F)
- 输出特征图 (N, OH, OW, F) = 矩阵乘法结果

其中：
- N: batch size
- H, W: 输入高度和宽度
- C: 输入通道数
- KH, KW: 卷积核高度和宽度
- F: 输出通道数（滤波器数量）
- OH, OW: 输出高度和宽度 = floor((H + 2P - KH)/S + 1), floor((W + 2P - KW)/S + 1)
- P: padding
- S: stride

## 2. 支持的卷积配置

### 2.1 数据类型

- **FP8 (E4M3)**: 8位浮点格式
- **BF16**: 16位浮点格式
- **可配置**: 通过 CSR 寄存器选择数据类型

### 2.2 卷积参数范围

| 参数 | 最小值 | 最大值 | 说明 |
|------|--------|--------|------|
| 输入高度 H | 1 | 2048 | 支持常见图像尺寸 |
| 输入宽度 W | 1 | 2048 | 支持常见图像尺寸 |
| 输入通道 C | 1 | 2048 | 2^11 |
| 卷积核高度 KH | 1 | 15 | 支持 1×1, 3×3, 5×5, 7×7 等 |
| 卷积核宽度 KW | 1 | 15 | 支持 1×1, 3×3, 5×5, 7×7 等 |
| 输出通道 F | 1 | 2048 | 2^11 |
| Padding P_H | 0 | 15 | 高度方向 padding |
| Padding P_W | 0 | 15 | 宽度方向 padding |
| Stride S_H | 1 | 8 | 高度方向 stride |
| Stride S_W | 1 | 8 | 宽度方向 stride |
| Dilation D_H | 1 | 4 | 高度方向 dilation (可选) |
| Dilation D_W | 1 | 4 | 宽度方向 dilation (可选) |

### 2.3 常用配置支持

| 配置类型 | H×W | C | KH×KW | F | S | P |
|---------|------|---|-------|---|---|---|
| 输入层 (224×224) | 224×224 | 3 | 7×7 | 64 | 2 | 3 |
| 输入层 (256×256) | 256×256 | 3 | 7×7 | 64 | 2 | 3 |
| 中间层 (3×3) | 可变 | 64-2048 | 3×3 | 64-2048 | 1 | 1 |
| 中间层 (1×1) | 可变 | 64-2048 | 1×1 | 64-2048 | 1 | 0 |
| Depthwise | 可变 | 64-2048 | 3×3 | C | 1 | 1 |
| Pointwise | 可变 | 64-2048 | 1×1 | 64-2048 | 1 | 0 |

## 3. 系统架构

### 3.1 顶层模块接口

```
Im2ColTop
├── 配置接口 (Tilelink UH / CSR)
├── 任务接口 (TensorInst)
├── URAM 读端口 0 (32 读端口)
├── URAM 读端口 1 (32 读端口)
├── URAM 写端口 (32 写端口)
├── 完成信号
└── 记分板同步信号
```

### 3.2 模块层次结构

```
Im2ColTop (顶层)
├── Im2ColCSR (控制状态寄存器)
├── Im2ColScoreboard (记分板)
├── Im2ColTaskGen (任务生成器)
│   ├── Im2ColAddrGen (地址生成器)
│   └── Im2ColPaddingCtrl (Padding 控制器)
├── Im2ColDataPath (数据通路)
│   ├── Im2ColReadEngine (读数据引擎)
│   ├── Im2ColDataRearrange (数据重排)
│   │   ├── Im2ColWindowExtractor (窗口提取)
│   │   └── Im2ColPaddingUnit (Padding 单元)
│   └── Im2ColWriteEngine (写数据引擎)
└── Im2ColMemInterface (URAM 接口)
    ├── Im2ColReadArbiter (读请求仲裁)
    └── Im2ColWriteArbiter (写请求仲裁)
```

### 3.3 数据流向

```
输入特征图 (URAM)
    ↓
[Im2ColReadEngine] - 32 并行读请求
    ↓
[Im2ColWindowExtractor] - 提取滑动窗口
    ↓
[Im2ColPaddingUnit] - 处理边界 padding
    ↓
[Im2ColDataRearrange] - 重排为列格式
    ↓
[Im2ColWriteEngine] - 32 并行写请求
    ↓
输出列矩阵 (URAM)
```

## 4. 详细模块设计

### 4.1 Im2ColParams 配置类

```scala
case class Im2ColParams(
  addrWidth: Int = 20,           // URAM 地址宽度
  idWidth: Int = 9,               // 请求 ID 宽度
  maxURAMReqs: Int = 32,          // 最大 URAM 请求数/周期
  dataWidth: Int = 64,            // URAM 数据宽度 (8B)
  readPorts: Int = 32,            // 读端口数
  writePorts: Int = 32,           // 写端口数
  portsPerChannel: Int = 4,       // 每通道端口数

  // 卷积参数位宽
  hWidth: Int = 12,                // 高度位宽 (max 4096)
  wWidth: Int = 12,                // 宽度位宽
  cWidth: Int = 12,                // 通道位宽
  fWidth: Int = 12,                // 输出通道位宽
  kernelWidth: Int = 4,            // 卷积核尺寸位宽 (max 15)
  strideWidth: Int = 3,            // stride 位宽 (max 8)
  padWidth: Int = 4,               // padding 位宽 (max 15)

  // 内部缓冲
  lineBufferSize: Int = 2048,      // 行缓冲大小
  windowBufferSize: Int = 256       // 窗口缓冲大小
)
```

### 4.2 Im2ColCSR - 控制状态寄存器

| 寄存器 | 地址 | 功能 |
|--------|------|------|
| CTRL | 0x00 | 控制寄存器 (启动、停止、数据类型选择) |
| STATUS | 0x08 | 状态寄存器 (忙、完成、错误) |
| INPUT_H | 0x10 | 输入高度 H |
| INPUT_W | 0x18 | 输入宽度 W |
| INPUT_C | 0x20 | 输入通道 C |
| KERNEL_H | 0x28 | 卷积核高度 KH |
| KERNEL_W | 0x30 | 卷积核宽度 KW |
| OUTPUT_F | 0x38 | 输出通道 F |
| PAD_H | 0x40 | 高度方向 Padding P_H |
| PAD_W | 0x48 | 宽度方向 Padding P_W |
| STRIDE_H | 0x50 | 高度方向 Stride S_H |
| STRIDE_W | 0x58 | 宽度方向 Stride S_W |
| DILATION_H | 0x60 | 高度方向 Dilation D_H |
| DILATION_W | 0x68 | 宽度方向 Dilation D_W |
| INPUT_BASE | 0x70 | 输入特征图基地址 |
| OUTPUT_BASE | 0x78 | 输出列矩阵基地址 |
| PAD_VALUE | 0x80 | Padding 值 (FP8/BF16) |

### 4.3 Im2ColTaskGen - 任务生成器

负责将卷积参数分解为可并行执行的任务：

**功能：**
- 计算输出尺寸 OH = floor((H + 2P_H - (D_H*(KH-1)+1))/S_H + 1)
- 计算输出尺寸 OW = floor((W + 2P_W - (D_W*(KW-1)+1))/S_W + 1)
- 生成输入读取地址序列
- 生成输出写入地址序列
- 管理任务队列和状态

**任务粒度：**
- 每个任务处理一个输出位置 (oh, ow) 对应的窗口
- 或者按行/列分块处理，优化数据复用

### 4.4 Im2ColAddrGen - 地址生成器

**输入地址计算：**

对于每个输出位置 (oh, ow)，需要读取的输入窗口坐标：
```
for kh in 0..KH-1:
  for kw in 0..KW-1:
    for c in 0..C-1:
      ih = oh * S_H - P_H + kh * D_H
      iw = ow * S_W - P_W + kw * D_W
      if 0 <= ih < H and 0 <= iw < W:
        addr = INPUT_BASE + ((ih * W + iw) * C + c) * elemSize
      else:
        padding
```

**输出地址计算：**
```
列矩阵索引 = (oh * OW + ow) * (KH * KW * C)
addr = OUTPUT_BASE + 列矩阵索引 * elemSize
```

**地址优化：**
- 利用数据局部性：同一行的多个窗口共享行数据
- 地址生成流水线化
- 支持非对齐访问处理（但 URAM 访问对齐到 8B）

### 4.5 Im2ColReadEngine - 读数据引擎

**功能：**
- 每周期发出最多 32 个 URAM 读请求
- 管理读请求的 ID 和重排序
- 处理乱序返回的读响应
- 数据缓冲和重组

**设计要点：**
- 请求队列：存储待发送的读请求
- ID 管理：分配和跟踪请求 ID
- 重排序缓冲：按请求顺序重组响应数据
- 流水线段数：与 URAM 读延迟匹配 (7 周期)

### 4.6 Im2ColWindowExtractor - 窗口提取器

**功能：**
- 从输入数据流中提取卷积窗口
- 处理非连续的内存访问模式
- 组装完整的窗口数据

**实现方式：**
- 行缓冲 (Line Buffer): 存储 KH 行数据
- 窗口寄存器文件: 暂存当前窗口
- 多路选择器: 从行缓冲中选择所需数据

**行缓冲设计：**
- 深度: max(W) 或分块处理
- 宽度: C * elemSize
- 端口数: 支持并行读取 KH * KW 个元素

### 4.7 Im2ColPaddingUnit - Padding 单元

**功能：**
- 检测边界位置
- 对越界访问插入 padding 值
- 支持 zero-padding 和可配置 padding 值

**Padding 检测逻辑：**
```scala
val ih = oh * S_H - P_H + kh * D_H
val iw = ow * S_W - P_W + kw * D_W
val needPad = (ih < 0.U) || (ih >= H.U) || (iw < 0.U) || (iw >= W.U)
val outData = Mux(needPad, padValue, inputData)
```

**优化：**
- 预先计算每个窗口的 padding 掩码
- 支持部分窗口 padding（仅某些元素需要 padding）

### 4.8 Im2ColDataRearrange - 数据重排

**功能：**
- 将窗口数据 (KH × KW × C) 展平为一维向量
- 按矩阵乘法要求的顺序排列
- 数据打包：每个 URAM 写入 8B 数据

**数据顺序：**
```
输出向量顺序：
[c0, kh0, kw0], [c1, kh0, kw0], ..., [cC-1, kh0, kw0],
[c0, kh0, kw1], [c1, kh0, kw1], ..., [cC-1, kh0, kw1],
...
[c0, kh1, kw0], [c1, kh1, kw0], ..., [cC-1, kh1, kw0],
...
[c0, khKH-1, kwKW-1], ..., [cC-1, khKH-1, kwKW-1]
```

或者按通道优先顺序（根据矩阵乘法单元需求）。

### 4.9 Im2ColWriteEngine - 写数据引擎

**功能：**
- 每周期发出最多 32 个 URAM 写请求
- 数据打包和对齐
- 写响应处理

**设计要点：**
- 写数据 FIFO: 缓冲待写入数据
- 写请求队列: 管理写地址和控制信息
- 字节使能生成: 处理部分写入（如需要）

### 4.10 Im2ColMemInterface - 存储器接口

**URAM 接口（与现有 Adv2R1WURAM 兼容）：**

```scala
// 读端口 0 - 用于读取输入特征图
val uramRReq0 = Vec(readPorts, Decoupled(new AdvURAMReq(addrWidth, idWidth, 64)))
val uramRResp0 = Flipped(Vec(readChannel, Decoupled(Vec(portsPerChannel,
  new AdvURAMResp(addrWidth, idWidth, 64)))))

// 读端口 1 - 可选，用于双缓冲或并行读取
val uramRReq1 = Vec(readPorts, Decoupled(new AdvURAMReq(addrWidth, idWidth, 64)))
val uramRResp1 = Flipped(Vec(readChannel, Decoupled(Vec(portsPerChannel,
  new AdvURAMResp(addrWidth, idWidth, 64)))))

// 写端口 - 用于写入输出列矩阵
val uramWReq = Vec(writePorts, Decoupled(new AdvURAMReq(addrWidth, idWidth, 64)))
val uramWData = Output(Vec(writePorts, UInt(64.W)))
val uramWResp = Flipped(Vec(writeChannel, Decoupled(Vec(portsPerChannel,
  new AdvURAMWResp(addrWidth, idWidth, 64)))))
```

## 5. 性能优化策略

### 5.1 数据复用优化

**行缓冲复用：**
- 当 S_H = 1 时，相邻窗口共享 KH-1 行数据
- 使用滑动窗口方式更新行缓冲，避免重复读取

**列数据复用：**
- 当 S_W = 1 时，相邻窗口共享 KW-1 列数据
- 使用移位寄存器或 FIFO 实现列数据滑动

### 5.2 并行处理策略

**输出位置并行：**
- 同时处理多个输出位置 (oh, ow)
- 每个输出位置独立生成窗口

**通道并行：**
- 同时读取/处理多个通道数据
- 利用 URAM 的多端口特性

**Kernel 元素并行：**
- 同时提取窗口内的多个 kernel 元素
- KH × KW 并行度

### 5.3 存储器访问优化

**访问模式：**
- 尽量连续读取同一行数据，提高 URAM 效率
- 批量发送请求，充分利用 32 个端口

**地址对齐：**
- 确保 URAM 访问对齐到 8B 边界
- 打包多个元素到一个 64-bit 字中

**Bank 冲突避免：**
- 分析 URAM bank 映射（地址低位作为 bank 索引）
- 调整访问顺序或地址 swizzling 减少冲突

### 5.4 流水线设计

**三级流水线：**
1. **地址生成级**: 计算读/写地址
2. **数据提取级**: 读取 URAM，提取窗口
3. **数据输出级**: padding, 重排, 写入 URAM

**旁路和转发：**
- 处理数据依赖
- 减少流水线气泡

## 6. 与矩阵乘法单元的集成

### 6.1 数据格式匹配

确保 im2col 输出格式与 MatTop 输入格式兼容：

**MatTop 期望：**
- A 矩阵: M × K (列矩阵)
- B 矩阵: K × N (权重矩阵)
- 数据类型: FP8 或 BF16
- 存储格式: 按 tile 组织

### 6.2 任务协调

使用记分板 (Scoreboard) 同步 im2col 和矩阵乘法：

```
1. Im2Col 完成一个 tile 的列矩阵生成
2. Im2Col 向记分板发送完成信号
3. MatTop 等待记分板信号后开始矩阵乘法
4. 双缓冲机制：im2col 生成下一个 tile 时，MatTop 处理当前 tile
```

### 6.3 双缓冲设计

使用两组 URAM 区域实现双缓冲：

```
时间线:
T0: Im2Col 写入 Buffer A | MatTop 读取 Buffer B (空闲)
T1: Im2Col 写入 Buffer B | MatTop 读取 Buffer A
T2: Im2Col 写入 Buffer A | MatTop 读取 Buffer B
...
```

## 7. 配置和编程模型

### 7.1 指令格式

复用 TensorInst 格式，新增 im2col 操作码：

```
instWord[31:28] = 0b0010 (im2col 任务)
instWord[27:25] = CSR 选择
instWord[12]     = 保留
```

### 7.2 编程流程

```c
// 1. 配置 CSR 寄存器
write_csr(IM2COL_INPUT_H, 224);
write_csr(IM2COL_INPUT_W, 224);
write_csr(IM2COL_INPUT_C, 3);
write_csr(IM2COL_KERNEL_H, 7);
write_csr(IM2COL_KERNEL_W, 7);
write_csr(IM2COL_OUTPUT_F, 64);
write_csr(IM2COL_PAD_H, 3);
write_csr(IM2COL_PAD_W, 3);
write_csr(IM2COL_STRIDE_H, 2);
write_csr(IM2COL_STRIDE_W, 2);
write_csr(IM2COL_INPUT_BASE, input_addr);
write_csr(IM2COL_OUTPUT_BASE, output_addr);
write_csr(IM2COL_PAD_VALUE, 0);

// 2. 发送 im2col 指令
tensor_inst(IM2COL_OP, input_addr, weight_addr, output_addr);

// 3. 等待完成
wait_scoreboard(im2col_completion);

// 4. 启动矩阵乘法
tensor_inst(MMA_OP, output_addr, weight_addr, result_addr);
```

## 8. 实现方案

### 8.1 分阶段实现计划

**阶段 1: 基础框架 (Week 1-2)**
- Im2ColParams 定义
- Im2ColCSR 模块
- 顶层接口定义
- 简单测试框架

**阶段 2: 地址生成和存储器接口 (Week 3-4)**
- Im2ColAddrGen
- Im2ColReadEngine
- Im2ColWriteEngine
- Im2ColMemInterface
- 基础读写测试

**阶段 3: 数据通路 (Week 5-6)**
- Im2ColWindowExtractor (简单版本: 无行缓冲)
- Im2ColPaddingUnit
- Im2ColDataRearrange
- 集成测试 (3×3 卷积)

**阶段 4: 优化 (Week 7-8)**
- 行缓冲优化
- 并行度提升
- 性能调优
- 完整测试套件

**阶段 5: 系统集成 (Week 9-10)**
- 与 MatTop 集成
- 双缓冲支持
- 端到端卷积测试
- 文档完善

### 8.2 关键文件列表

```
src/main/scala/rvtng/im2col/
├── Im2ColParams.scala          # 参数定义
├── Im2ColBundle.scala          # 接口定义
├── Im2ColCSR.scala             # 控制状态寄存器
├── Im2ColScoreboard.scala      # 记分板
├── Im2ColTaskGen.scala         # 任务生成器
├── Im2ColAddrGen.scala         # 地址生成器
├── Im2ColReadEngine.scala      # 读引擎
├── Im2ColWriteEngine.scala     # 写引擎
├── Im2ColWindowExtractor.scala # 窗口提取
├── Im2ColPaddingUnit.scala     # Padding 单元
├── Im2ColDataRearrange.scala   # 数据重排
├── Im2ColDataPath.scala        # 数据通路
├── Im2ColMemInterface.scala    # 存储器接口
├── Im2ColTop.scala             # 顶层模块
└── Im2ColTestTop.scala         # 测试顶层

src/test/scala/rvtng/neomat/
└── Im2ColTopSpec.scala         # ScalaTest + ChiselSim 测试
```

### 8.3 测试策略

**单元测试：**
- 地址生成器测试：验证各种卷积配置下的地址计算
- Padding 单元测试：验证边界处理
- 数据重排测试：验证输出格式

**集成测试：**
- 1×1 卷积测试
- 3×3 卷积测试 (stride 1, padding 1)
- 7×7 卷积测试 (stride 2, padding 3)
- 不同分辨率测试 (224×224, 256×256 等)

**端到端测试：**
- 与矩阵乘法单元一起测试
- 验证完整卷积流程
- 与软件参考实现对比结果

## 9. 总结

本设计文档描述了一个高效的 im2col 硬件单元，具有以下特点：

- **灵活配置**: 支持多种常见卷积配置
- **高性能**: 利用 32 并行 URAM 端口实现高吞吐量
- **优化设计**: 行缓冲、数据复用、流水线等优化策略
- **易于集成**: 与现有矩阵乘法单元无缝配合
- **完整验证**: 分阶段测试策略确保功能正确性

该单元将显著提升卷积神经网络推理的性能，特别是在计算机视觉应用中。
