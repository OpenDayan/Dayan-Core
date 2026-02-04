# 矩阵处理单元 (MAT)

矩阵处理单元 (Matrix Processing Unit, MAT) 是 RVTNG NPU 的核心运算单元，负责高效的矩阵乘法和累加运算。

## 模块概述

MAT 模块位于 `src/main/scala/rvtng/neomat/` 目录，主要文件包括：

| 文件 | 说明 |
|------|------|
| `MatTop.scala` | MAT 顶层模块 |
| `MatParams.scala` | MAT 参数定义 |
| `MatExec.scala` | 矩阵执行单元 |
| `MatTaskGen.scala` | 任务生成器 |
| `MatProducerTaskGen.scala` | 生产任务生成器 |
| `MatConsumerTaskGen.scala` | 消费任务生成器 |
| `MatPostProcess.scala` | 后处理单元 |
| `MatPostProcessTaskGen.scala` | 后处理任务生成器 |
| `MatMemLoadTaskIssue.scala` | 内存加载任务分发 |
| `MatMemStoreTaskIssue.scala` | 内存存储任务分发 |
| `MatTileRegisters.scala` | Tile 寄存器 |
| `MatScoreboard.scala` | MAT 计分板 |
| `MatControlStatusRegistersStatus.scala` | CSR 控制和状态寄存器 |

## MatParams 参数定义

### 参数结构

```scala
case class MatParams(
  // 地址位宽
  val addrWidth: Int = 20,
  val MNKWidth: Int = 16,

  // 存驻比 (驻留 Tile 数量)
  sM: Int = 2,  // M 方向驻留 Tile 数
  sN: Int = 2,  // N 方向驻留 Tile 数
  sK: Int = 16, // K 方向驻留 Tile 数

  // 运算器尺寸 (Tile 大小)
  cM: Int = 8,  // M 方向 Tile 大小
  cN: Int = 8,  // N 方向 Tile 大小
  cK: Int = 32, // K 方向 Tile 大小

  // 内部精度：累加器
  wE: Int = 9,  // 指数位宽
  wF: Int = 25, // 尾数位宽

  // 总线参数
  busChannel: Int = 8,      // 读总线通道数
  channelWidth: Int = 32,   // 通道位宽
  idWidth: Int = 9,        // 事务 ID 位宽

  // 写总线异构参数
  busWriteChannel: Int = 2, // 写总线通道数

  // TCSR Bank 个数
  tcsrBanks: Int = 8
)
```

### 计算参数

MAT 参数自动计算以下派生参数：

```scala
// Tile 寄存器数量
val countATile = sM * sK      // A 矩阵 Tile 数量
val countBTile = sN * sK      // B 矩阵 Tile 数量
val countCTile = sM * sN      // C 矩阵 Tile 数量
val countPETile = sM * sN * 2 // PE Tile 数量

// 位宽
val log2SM = log2Ceil(sM)
val log2SN = log2Ceil(sN)
val log2SK = log2Ceil(sK)
// ...
```

## MatTop 顶层模块

### 模块接口

```scala
class MatTop(params: MatParams) extends Module {
  val io = IO(new Bundle {
    // 指令接口
    val instReq = Flipped(Decoupled(new TensorInst))
    val instResp = Decoupled(new TensorResp)
    val sbComp = Decoupled(new ScoreboardComp())
    val finish = Output(Bool())

    // URAM 接口
    val uramRReq0 = Vec(readPorts, Decoupled(new AdvURAMReq(...)))
    val uramRReq1 = Vec(readPorts, Decoupledable(new AdvURAMReq(...)))
    val uramWReq  = Vec(writePorts, Decoupled(new AdvURAMReq(...)))
    val uramWData = Output(Vec(writePorts, UInt(64.W)))
    val uramRResp0 = Flipped(Vec(readChannel, Decoupled(...)))
    val uramRResp1 = Flipped(Vec(readChannel, Decoupled(...)))
    val uramWResp  = Flipped(Vec(writeChannel, Decoupled(...)))
  })
}
```

### 子模块结构

```
┌─────────────────────────────────────────────────────────────┐
│                         MatTop                           │
├─────────────────────────────────────────────────────────────┤
│  ┌──────────┐   ┌──────────┐   ┌──────────┐             │
│  │   CSR    │   │   Task   │   │   Post   │             │
│  │          │   │  Gen     │   │ Process  │             │
│  └────┬─────┘   └────┬─────┘   └────┬─────┘             │
│       │               │               │                    │
│       │               │               │                    │
│  ┌────┴───────────────┴───────────────┴─────┐             │
│  │                  MatExec                  │             │
│  │   ┌────────┐   ┌────────┐   ┌────────┐ │             │
│  │   │  A-Load│   │  PE    │   │ C-Store│ │             │
│  │   └────────┘   └────────┘   └────────┘ │             │
│  └────┬────────────────────────────────────┘             │
│       │                                               │
│  ┌────┴────────────────────────────────────┐             │
│  │          URAM Switch (us0/us1/us2)    │             │
│  └────────────────────────────────────────┘             │
└─────────────────────────────────────────────────────────────┘
```

### 模块连接

#### 指令解码

```scala
// 指令类型解码
private val decodeTaskSpilt = io.instReq.bits.instWord(31, 28) === 0b0001.U
private val decodeCsrReq    = io.instReq.bits.instWord(31, 27) === 0b00000.U
private val decodeCompReq   = io.instReq.bits.instWord(31, 27) === 0b00001.U
```

#### CSR 连接

```scala
csr.instReq.bits  := io.instReq.bits
csr.instReq.valid := io.instReq.valid & decodeCsrReq
```

#### 任务生成器连接

```scala
tgen.cmdIn.valid := io.instReq.valid & decodeTaskSpilt
tgen.cmdIn.bits.bf16 := curIsBF16
tgen.cmdIn.bits.mma  := !io.instReq.bits.instWord(12)
tgen.cmdIn.bits.aBaseAddr := io.instReq
```

## MatExec 执行单元

### 功能说明

执行单元负责实际的矩阵运算，包括：

1. **A 矩阵加载**: 从 URAM 加载 A 矩阵的 Tile
2. **B 矩阵加载**: 从 URAM 加载 B 矩阵的 Tile
3. **PE 运算**: 执行点积和累加
4. **C 矩阵存储**: 将结果存储到 URAM

### 数据流

```
URAM A → Tile Reg A → PE Array → Tile Reg C → URAM C
              ↑              ↑
URAM B → Tile Reg B ────────┘
```

### PE 阵列

PE (Processing Element) 阵列是 MAT 的核心计算单元：

- **PE 数量**: sM × sN
- **每个 PE**: 执行 cM × cN × cK 的点积
- **数据类型**: 支持 FP8/BF16 输入，FP32 累加

### 融合点积

MAT 使用融合点积技术，在 PE 内部完成：

1. **读取**: 读取 A 和 B 的元素
2. **乘法**: 执行元素乘法
3. **累加**: 累加到 C 寄存器
4. **写回**: 将结果写回 Tile 寄存器

## MatTaskGen 任务生成器

### 功能说明

任务生成器负责将大矩阵分解为 Tile 级任务：

```
大矩阵 M×N×K
    │
    ▼
┌─────────────────────┐
│  Tile 分解          │
│  sM×sN×sK          │
└─────────────────────┘
    │
    ▼
Tile 任务序列
```

### 任务类型

| 任务类型 | 说明 |
|----------|------|
| LOAD_A   | 加载 A 矩阵 Tile |
| LOAD_B   | 加载 B 矩阵 Tile |
| COMPUTE  | 执行点积运算 |
| STORE_C  | 存储 C 矩阵 Tile |

### 流水线设计

任务生成器采用流水线设计提高吞吐量：

- **生产阶段**: 生成新任务
- **消费阶段**: 接受任务完成通知
- **调度阶段**: 调度任务到执行单元

## MatTileRegisters Tile 寄存器

### 功能说明

Tile 寄存器用于在 PE 阵列附近驻留矩阵 Tile，减少 URAM 访问。

### 寄存器分配

| 寄存器组 | 容量 | 用途 |
|----------|------|------|
| A-Tile Reg | sM × sK | 驻留 A 矩阵 Tile |
| B-Tile Reg | sN × sK | 驻留 B 矩阵 Tile |
| C-Tile Reg | sM × sN | 驻留 C 矩阵 Tile |
| PE Reg | sM × sN × 2 | PE 本地寄存器 |

### 寄存器复用

Tile 寄存器采用循环复用策略：

1. **满载检测**: 检测寄存器是否已满
2. **替换策略**: 循环替换最旧的 Tile
3. **命中优化**: 优先使用已加载的 Tile

## MatControlStatusRegisters CSR

### 功能说明

CSR 提供对 MAT 的控制和状态访问。

### 控制寄存器

| 寄存器 | 位宽 | 说明 |
|--------|------|------|
| M | 16位 | 矩阵 M 维度 |
| N | 16位 | 矩阵 N 维度 |
| K | 16位 | 矩阵 K 维度 |
| AStride | 16位 | A 矩阵步长 |
| BStride | 16位 | B 矩阵步长 |
| CStride | 16位 | C 矩阵步长 |
| DataType | 1位 | 数据类型 (0:BF16, 1:FP8) |
| ASwizzleMBS | 8位 | A 矩阵地址交换模式 |
| BSwizzleMBS | 8位 | B 矩阵地址交换模式 |
| CSwizzleMBS | 8位 | C 矩阵地址交换模式 |
| PersistentMode | 1位 | 持久化模式 |

### 状态寄存器

| 寄存器 | 位宽 | 说明 |
|--------|------|------|
| Busy | 1位 | 忙标志 |
| Progress | 32位 | 执行进度 |
| Error | 32位 | 错误码 |

## MatMemLoadTaskIssue 加载任务分发

### 功能说明

负责将加载任务分发到 URAM 接口。

### 接口定义

```scala
class MatMemLoadTaskIssue(params: MatParams, ...)
  val io = IO(new Bundle {
    // 任务请求接口
    val busRReq = Vec(outstandingTasks, Decoupled(...))
    val busRResp = Flipped(Vec(outstandingTasks, Decoupled(...)))
    val busRAck = Flipped(Vec(outstandingTasks, Decoupled(...)))

    // URAM 接口
    val uramReq = Vec(ports, Decoupled(new AdvURAMReq(...)))
    val uramResp = Flipped(Vec(channels, Decoupled(...)))
  })
}
```

### 地址生成

支持多种地址模式：

- **线性地址**: 连续的线性地址
- **分块地址**: Tile 分块地址
- **交换地址**: 支持地址交换模式

## MatPostProcess 后处理单元

### 功能说明

后处理单元在矩阵运算完成后对结果进行处理：

1. **归一化**: 归一化结果
2. **量化**: 量化到低精度格式
3. **激活**: 应用激活函数

### 后处理类型

| 类型 | 说明 |
|------|------|
| NONE | 无后处理 |
| RELU | ReLU 激活函数 |
| NORM | 归一化 |
| QUANT | 量化 |

## MatScoreboard 计分板

### 功能说明

MAT 计分板跟踪 Tile 任务执行状态。

### 计分板条目

```scala
class MatScoreboardEntry extends Bundle {
  val taskId = UInt(16.W)
  val tileId = UInt(8.W)
  val inFlight = Bool()
  val completed = Bool()
}
```

### 完成机制

1. **任务发射**: 记录任务发射
2. **完成跟踪**: 跟踪每个 Tile 的完成
3. **整体完成**: 所有 Tile 完成后发出完成信号

## 矩阵乘法流程

### 完整流程

```
1. 接收指令
   │
   ▼
2. 解码 CSR 参数 (M, N, K, Stride, ...)
   │
   ▼
3. 任务生成 (分解为 Tile)
   │
   ▼
4. 循环: for (m in 0..M, n in 0..N, k in 0..K)
   │
   ├─→ 加载 A Tile (如果未驻留)
   │
   ├─→ 加载 B Tile (如果未驻留)
   │
   ├─→ 执行点积运算
   │
   └─→ 存储 C Tile (如果已满)
       │
       ▼
5. 后处理
   │
   ▼
6. 完成响应
```

### 性能分析

#### 计算量

```
总乘加次数 = M × N × K
每周期乘加 = sM × sN × cM × cN × cK
总周期数 = (M × N × K) / (sM × sN × cM × cN × cK)
```

#### 带宽需求

```
A 矩阵带宽 = (M × K) × 输入位宽
B 矩阵带宽 = (N × K) × 输入位宽
C 矩阵带宽 = (M × N) × 输出位宽
```

## 配置示例

### 小型配置

```scala
MatParams(
  sM = 2, sN = 2, sK = 4,
  cM = 4, cN = 4, cK = 16,
  busChannel = 4,
  busWriteChannel = 1
)
```

### 中型配置 (默认)

```scala
MatParams(
  sM = 2, sN = 2, sK = 16,
  cM = 8, cN = 8, cK = 32,
  busChannel = 8,
  busWriteChannel = 2
)
```

### 大型配置

```scala
MatParams(
  sM = 4, sN = 4, sK = 32,
  cM = 16, cN = 16, cK = 32,
  busChannel = 16,
  busWriteChannel = 4
)
```

## 测试

### 单元测试

```bash
# 编译测试
make MatTestTop

# 运行测试
./build/MatTestTop/out/MatTestTop
```

### 矩阵测试

```bash
# 运行矩阵测试套件
make run_mattest
```

### 测试场景

- **小矩阵**: 8×8×8
- **中型矩阵**: 32×32×32
- **大型矩阵**: 128×128×128
- **非方阵**: 64×128×32
- **多批次**: 4×64×64×64
