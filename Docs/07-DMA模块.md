# 直接内存访问 (DMA)

直接内存访问 (Direct Memory Access, DMA) 控制器负责高效的数据搬移，支持片内 URAM 和外部 DRAM 之间的数据传输。

## 模块概述

DMA 模块位于 `src/main/scala/rvtng/dma/` 目录，主要文件包括：

| 文件 | 说明 |
|------|------|
| `DMATop.scala` | DMA 顶层模块 |
| `DMAParams.scala` | DMA 参数定义 |
| `DMAControlStatusRegisters.scala` | DMA CSR |
| `DMATaskGen.scala` | DMA 任务生成器 |
| `DMAIssueQueue.scala` | DMA 指令队列 |
| `DMAGroupReqSpilt.scala` | DMA 分组请求拆分 |
| `DMAReorderTransposeBuffer.scala` | 重排转置缓冲 |
| `DMATLReader.scala` | TileLink 读操作 |
| `DMATLWriter.scala` | TileLink 写操作 |
| `DMAURAMReader.scala` | URAM 读操作 |
| `DMAURAMWriter.scala` | URAM 写操作 |
| `DMAPublicWriter.scala` | 公共写操作 |

## DMAParams 参数定义

### 参数结构

```scala
case class DMAParams(
  addressBits: Int = 48,           // 地址位宽
  dataBits: Int = 512,              // 数据位宽
  sourceBits: Int = 9,              // 源 ID 位宽
  sinkBits: Int = 4,                // 目标 ID 位宽
  tcsrBanks: Int = 8,               // TCSR Bank 数量
  transposeLog2CNSize: Int = 3,      // 转置 log2(CN) 大小
  byteType: UInt = UInt(8.W),      // 字节类型
  uramAddrBits: Int = 20,           // URAM 地址位宽
  uramPortPerChannel: Int = 4,      // URAM 端口/通道
  dmaIQSize: Int = 32               // DMA 指令队列大小
)
```

### 派生参数

```scala
val log2MaxOutStanding: Int = sourceBits - 1  // 最大未完成事务
val log2N: Int = log2Ceil(dataBits / byteType.getWidth)  // 数据元素数
val N: Int = 1 << log2N
val sizeBits = log2Ceil(log2Ceil(dataBits / 8))  // 大小位宽
```

### 参数说明

| 参数 | 说明 | 默认值 |
|------|------|--------|
| addressBits | 外部存储地址位宽 | 48 |
| dataBits | 数据传输位宽 | 512 |
| sourceBits | 源 ID 位宽 (最大未完成事务) | 9 |
| sinkBits | 目标 ID 位宽 | 4 |
| tcsrBanks | CSR Bank 数量 | 8 |
| transposeLog2CNSize | 转置缓冲大小参数 | 3 |
| uramAddrBits | URAM 地址位宽 | 20 |
| uramPortPerChannel | URAM 端口/通道 | 4 |
| dmaIQSize | 指令队列大小 | 32 |

## DMATop 顶层模块

### 模块接口

```scala
class DMATop(params: DMAParams, useAxi: Boolean) extends Module {
  // 指令接口
  val instReq = IO(Flipped(Decoupled(new TensorInst())))
  val instResp = IO(Decoupled(new TensorResp()))
  val sbComp  = IO(Decoupled(new ScoreboardComp()))

  // URAM 接口
  val uramRReq  = IO(Vec(uramPort, Decoupled(new AdvURAMReq(...))))
  val uramRResp = IO(Flipped(Vec(uramChannel, Decoupled(...))))
  val uramWReq  = IO(Vec(uramPort, Decoupled(new AdvURAMReq(...))))
  val uramWData = IO(Output(Vec(uramPort, UInt(64.W))))
  val uramWResp = IO(Flipped(Vec(uramChannel, Decoupled(...))))

  // 总线接口 (AXI4 或 TileLink)
  val axi4 = if(useAxi) IO(new AXI4Bundle(axi4Parms)) else ...
  val tlRd = if(!useAxi) IO(new TLBundle(tlParms)) else ...
  val tlWr = if(!useAxi) IO(new TLBundle(tlParms)) else ...
}
```

### 子模块结构

```
┌──────────────────────────────────────────────────────────────┐
│                        DMATop                             │
├──────────────────────────────────────────────────────────────┤
│  ┌──────────┐   ┌──────────┐   ┌──────────┐              │
│  │  Issue   │   │   CSR    │   │  Task    │              │
│  │  Queue   │   │          │   │  Gen     │              │
│  └────┬─────┘   └────┬─────┘   └────┬─────┘              │
│       │               │               │                      │
│       │               └───────┬───────┘                      │
│       │                       │                              │
│  ┌────┴───────────────────────┴────────┐                   │
│  │          Reader Arbiter              │                   │
│  └────┬───────────────────────┬────────┘                   │
│       │                       │                              │
│  ┌────┴─────┐         ┌─────┴──────┐                    │
│  │ TLReader │         │ URAMReader  │                    │
│  └────┬─────┘         └─────┬──────┘                    │
│       │                     │                              │
│       ▼                     ▼                              │
│  ┌──────────────────────────────────┐                       │
│  │  Reorder Transpose Buffer      │                       │
│  └──────────────────────────────────┘                       │
│                     │                                      │
│                     ▼                                      │
│  ┌──────────────────────────────────┐                       │
│  │       Public Writer            │                       │
│  └────┬───────────────────────────┘                       │
│       │
│  ┌────┴─────┐         ┌─────┴──────┐                    │
│  │ TLWriter │         │ URAMWriter  │                    │
│  └──────────┘         └────────────┘                    │
└──────────────────────────────────────────────────────────────┘
```

### 模块连接

#### IssueQueue 连接

```scala
issueQueue.instReq <> instReq
issueQueue.instResp <> instResp
issueQueue.sbComp <> sbComp
issueQueue.csrReq <> csr.instReq
issueQueue.csrResp <> csr.instResp
issueQueue.taskSpiltReq <> taskGen.instReq
issueQueue.instFinish := pubWriter.instFinish
```

#### TaskGen 连接

```scala
taskGen.groupCtrlIf <> csr.groupCtrlIf
taskGen.groupReq <> rotb.groupReq
taskGen.transactionAlloc <> rotb.transactionAlloc
```

#### Reader Arbiter

```scala
// TileLink 和 URAM 读请求仲裁
tlReader.readReq.bits := taskGen.readReq.bits
tlReader.readReq.valid := taskGen.readReq.valid & taskGen.readReq.bits.isDRAM

uramReader.readReq.bits := taskGen.readReq.bits
uramReader.readReq.valid := taskGen.readReq.valid & !taskGen.readReq.bits.isDRAM

// 读响应仲裁
reader.in(0) <> tlReader.readResp
reader.in(1) <> uramReader.readResp
rotb.transactionComp <> reader.out
```

#### Writer Arbiter

```scala
// TileLink 和 URAM 写请求仲裁
tlWriter.writeReq.bits := pubWriter.outReqStream.bits
tlWriter.writeReq.valid := pubWriter.outReqStream.valid & pubWriter.outReqStream.bits.isDRAM

uramWriter.writeReq.bits := pubWriter.outReqStream.bits
uramWriter.writeReq.valid := pubWriter.outReqStream.valid & !pubWriter.outReqStream.bits.isDRAM

// 写响应仲裁
writer.in(0) <> tlWriter.writeResp
writer.in(1) <> uramWriter.writeResp
pubWriter.outCompStream <> writer.out
```

## DMAIssueQueue 指令队列

### 功能说明

DMA 指令队列用于缓冲和调度 DMA 指令。

### 队列结构

```scala
class DMAIssueQueue(params: DMAParams) extends Module {
  // 指令接口
  val instReq = IO(Flipped(Decoupled(new TensorInst)))
  val instResp = IO(Decoupled(new TensorResp))
  val sbComp  = IO(Decoupled(new ScoreboardComp))

  // CSR 接口
  val csrReq = IO(Decoupled(new TensorInst))
  val csrResp = IO(Flipped(Decoupled(new TensorResp)))

  // 任务拆分接口
  val taskSpiltReq = IO(Decoupled(new TensorInst))

  // 完成信号
  val instFinish = Input(Bool())
}
```

### 指令类型

| 指令类型 | 说明 |
|----------|------|
| DMA_CONFIG | 配置 DMA 参数 |
| DMA_COPY_DRAM_TO_URAM | 从 DRAM 复制到 URAM |
| DMA_COPY_URAM_TO_DRAM | 从 URAM 复制到 DRAM |
| DMA_COPY_URAM_TO_URAM | 在 URAM 间复制 |
| DMA_COMPLETE | 完成指令 |

## DMAControlStatusRegisters CSR

### 功能说明

DMA CSR 提供对 DMA 控制和状态的访问。

### 控制寄存器

| 寄存器 | 位宽 | 说明 |
|--------|------|------|
| SrcAddr | 48位 | 源地址 |
| DstAddr | 20位 | 目标地址 (URAM) |
| TransferSize | 32位 | 传输大小 (字节) |
| Stride | 32位 | 步长 |
| IsDRAM | 1位 | 是否访问 DRAM |
| TransposeEnable | 1位 | 是否启用转置 |
| Direction | 1位 | 传输方向 (0:读取, 1:写入) |

### 状态寄存器

| 寄存器 | 位宽 | 说明 |
|--------|------|------|
| Busy | 1位 | 忙标志 |
| Progress | 32位 | 传输进度 |
| Error | 32位 | 错误码 |

## DMATaskGen 任务生成器

### 功能说明

DMA 任务生成器将传输请求分解为多个事务。

### 任务分解

```
传输请求 (Size = 1024 字节)
    │
    ▼
分解为多个事务 (每个事务 512 位)
    │
    ▼
事务序列:
1. Address = 0, Size = 64
2. Address = 64, Size = 64
3. Address = 128, Size = 64
...
16. Address = 960, Size = 64
```

### 接口定义

```scala
class DMATaskGen(params: DMAParams) extends Module {
  // 指令接口
  val instReq = IO(Flipped(Decoupled(new TensorInst)))

  // CSR 接口
  val groupCtrlIf = IO(new Bundle {
    val req = Flipped(Decoupled(new TensorInst))
    val resp = Decoupled(new TensorResp)
  })

  // 读请求接口
  val readReq = IO(Decoupled(new ReadReq()))

  // 组请求接口
  val groupReq = IO(Flipped(Decoupled(new GroupReq())))

  // 事务分配接口
  val transactionAlloc = IO(Decoupled(new TransactionAlloc()))
}
```

## DMATLReader TileLink 读操作

### 功能说明

通过 TileLink 协议从外部存储读取数据。

### TileLink 通道

```scala
class DMATLReader(params: DMAParams) extends Module {
  // TileLink 接口
  val tl = IO(new TLBundle(tlParms))

  // 读请求接口
  val readReq = IO(Flipped(Decoupled(new ReadReq())))

  // 读响应接口
  val readResp = IO(Decoupled(new ReadResp()))
}
```

### TileLink 消息



| 消息类型 | 说明 |
|----------|------|
| A 通道 | 请求通道 |
| D 通道 | 响应通道 |
| C 通道 | 完成/确认通道 (可选) |

### 读请求流程

```
1. 准备读请求
   - a_opcode = Get
   - a_address = 源地址
   - a_size = 传输大小
   - a_source = 源 ID

2. 发送 A 通道消息

3. 等待 D 通道响应
   - d_opcode = AccessAckData
   - d_data = 响应数据
   - d_source = 源 ID
```

## DMATLWriter TileLink 写操作

### 功能说明

通过 TileLink 协议向外部存储写入数据。

### 写请求流程

```
1. 准备写请求
   - a_opcode = PutFullData
   - a_address = 目标地址
   - a_size = 传输大小
   - a_source = 源 ID
   - a_data = 写入数据

2. 发送 A 通道消息

3. 等待 D 通道响应
   - d_opcode = AccessAck
   - d_source = 源 ID
```

## DMAURAMReader URAM 读操作

### 功能说明

从 URAM 读取数据。

### 接口定义

```scala
class DMAURAMReader(params: DMAParams) extends Module {
  // URAM 读接口
  val uramReq = IO(Vec(uramPort, Decoupled(new AdvURAMReq(...))))
  val uramResp = IO(Flipped(Vec(uramChannel, Decoupled(...))))

  // 读请求接口
  val readReq = IO(Flipped(Decoupled(new ReadReq())))

  // 读响应接口
  val readResp = IO(Decoupled(new ReadResp()))
}
```

### URAM 读请求

```scala
// 分解为多个 URAM 请求
for (i <- 0 until uramPort) {
  uramReq(i).valid := readReq.valid
  uramReq(i).bits.address := baseAddress + i * 8
  uramReq(i).bits.id := transactionId
  uramReq(i).bits.byteEnable := 0xFF
}
```

## DMAURAMWriter URAM 写操作

### 功能说明

向 URAM 写入数据。

### 接口定义

```scala
class DMAURAMWriter(params: DMAParams) extends Module {
  // URAM 写接口
  val uramReq = IO(Vec(uramPort, Decoupled(new AdvURAMReq(...))))
  val uramWData = IO(Output(Vec(uramPort, UInt(64.W))))
  val uramResp = IO(Flipped(Vec(uramChannel, Decoupled(...))))

  // 写请求接口
  val writeReq = IO(Flipped(Decoupled(new WriteReq())))

  // 写响应接口
  val writeResp = IO(Decoupled(new WriteResp()))
}
```

### URAM 写请求

```scala
// 分解为多个 URAM 请求
for (i <- 0 until uramPort) {
  uramReq(i).valid := writeReq.valid
  uramReq(i).bits.address := baseAddress + i * 8
  uramReq(i).bits.id := transactionId
  uramReq(i).bits.byteEnable := 0xFF
  uramWData(i) := writeData.slice(i * 64, (i + 1) * 64)
}
```

## DMAReorderTransposeBuffer 重排转置缓冲

### 功能说明

ROTB (Reorder Transpose Buffer) 用于：

1. **请求重排**: 将乱序请求按顺序重新排列
2. **数据转置**: 支持矩阵数据的转置
3. **缓冲管理**: 缓冲传输数据

### 缓冲结构

```
┌─────────────────────────────────────┐
│      Reorder Transpose Buffer      │
├─────────────────────────────────────┤
│  ┌─────┬─────┬─────┬─────┐       │
│  │ Slot│ Slot│ Slot│ Slot│ ...  │
│  │  0  │  1  │  2  │  3  │       │
│  └──┬──┴──┬──┴──┬──┴──┬──┘       │
│     │      │      │      │          │
│     ▼      ▼      ▼      ▼          │
│  ┌──────────────────────────┐       │
│  │    转置逻辑             │       │
│  └──────────────────────────┘       │
└─────────────────────────────────────┘
```

### 转置逻辑

对于 2D 数据，转置逻辑如下：

```
输入布局:
[Row0] [Row1] [Row2] [Row3]
[Row4] [Row5] [Row6] [Row7]

转置后布局:
[Col0] [Col1] [Col2] [Col3]
[Col4] [Col5] [Col6] [Col7]
```

### 接口定义

```scala
class DMAReorderTransposeBuffer(params: DMAParams) extends Module {
  // 事务完成接口
  val transactionComp = IO(Flipped(Decoupled(new TransactionComp())))

  // 组请求接口
  val groupReq = IO(Decoupled(new GroupReq()))

  // 事务分配接口
  val transactionAlloc = IO(Flipped(Decoupled(new TransactionAlloc())))

  // 输出流接口
  val outStream = IO(Decoupled(new OutStream()))
}
```

## DMAPublicWriter 公共写操作

### 功能说明

DMAPublicWriter 统一处理 TileLink 和 URAM 写操作。

### 接口定义

```scala
class DMAPublicWriter(params: DMAParams) extends Module {
  // 输入流接口
  val inReqStream = IO(Flipped(Decoupled(new OutStream())))

  // 输出流接口
  val outReqStream = IO(Decoupled(new OutStream()))

  // 完成流接口
  val outCompStream = IO(Flipped(Decoupled(new OutStream())))

  // 完成信号
  val instFinish = Output(Bool())
}
```

## 数据流

### DRAM 到 URAM

```
DRAM
  │
  ▼
TileLink Reader
  │
  ▼
Reorder Transpose Buffer
  │
  ▼
URAM Writer
  │
  ▼
URAM
```

### URAM 到 DRAM

```
URAM
  │
  ▼
URAM Reader
  │
  ▼
Reorder Transpose Buffer
  │
  ▼
TileLink Writer
  │
  ▼
DRAM
```

### URAM 到 URAM

```
URAM (源)
  │
  ▼
URAM Reader
  │
  ▼
Reorder Transpose Buffer
  │
  ▼
URAM Writer
  │
  ▼
URAM (目标)
```

## AXI4 兼容性

### TileLink 到 AXI4 转换

DMA 支持通过 `TilelinkUHToAXI` 模块将 TileLink 转换为 AXI4：

```scala
val tlToAxi4 = Module(new TilelinkUHToAXI(tlParms))
tlToAxi4.axi4 <> axi4
tlReader.tl <> tlToAxi4.tlRd
tlWriter.tl <> tlToAxi4.tlWr
```

### AXI4 接口

```scala
val axi4 = IO(new AXI4Bundle(AXI4BundleParameters(
  addressBits = 48,
  dataBits = 512,
  idBits = 9
)))
```

## 性能分析

### 带宽

```
理论带宽 = dataBits / cycle_time
实际带宽 = 理论带宽 × 利用率
```

### 延迟

| 操作 | 延迟 (周期) |
|------|-------------|
| URAM 读 | 5-7 |
| URAM 写 | 5-7 |
| DRAM 读 | 50-200 |
| DRAM 写 | 50-200 |

### 资源占用

| 资源类型 | 用途 |
|----------|------|
| FIFO | 请求/响应缓冲 |
| BRAM | 转置缓冲 |
| LUT | 控制逻辑 |

## 测试

### 单元测试

```bash
# 编译测试
make DMATestTop

# 运行测试
./build/DMATestTop/out/DMATestTop
```

### 测试场景

- **DRAM 到 URAM**: 从外部存储加载到片内
- **URAM 到 DRAM**: 从片内存储到外部
- **URAM 到 URAM**: 片内数据复制
- **数据转置**: 转置 2D 数据

## 配置示例

### 默认配置

```scala
DMAParams = DMAParams(
  addressBits = 48,
  dataBits = 512,
  sourceBits = 9,
  sinkBits = 4,
  tcsrBanks = 8,
  transposeLog2CNSize = 3,
  byteType = UInt(8.W),
  uramAddrBits = 20,
  uramPortPerChannel = 4,
  dmaIQSize = 32
)
```

### 高性能配置

```scala
DMAParams = DMAParams(
  addressBits = 48,
  dataBits = 512,
  sourceBits = 12,         // 更多未完成事务
  sinkBits = 4,
  tcsrBanks = 16,         // 更多 Bank
  transposeLog2CNSize = 4,
  byteType = UInt(8.W),
  uramAddrBits = 20,
  uramPortPerChannel = 4,
  dmaIQSize = 64          // 更大队列
)
```

## 使用示例

### DRAM 到 URAM 传输

```scala
// 配置 DMA
csr.SrcAddr := 0x10000000      // DRAM 源地址
csr.DstAddr := 0x00001000      // URAM 目标地址
csr.TransferSize := 4096        // 4KB
csr.IsDRAM := 1.B              // 源是 DRAM
csr.Direction := 1.B            // 写入 URAM

// 发送指令
inst.instWord := DMA_COPY_DRAM_TO_URAM
inst.rs1Data := csr.SrcAddr
inst.rdData  := csr.DstAddr
```

### URAM 到 DRAM 传输

```scala
// 配置 DMA
csr.SrcAddr := 0x00001000      // URAM 源地址
csr.DstAddr := 0x20000000      // DRAM 目标地址
csr.TransferSize := 4096        // 4KB
csr.IsDRAM := 0.B              // 源不是 DRAM
csr.Direction := 0.B            // 读取 URAM

// 发送指令
inst.instWord := DMA_COPY_URAM_TO_DRAM
inst.rs1Data := csr.SrcAddr
inst.rdData  := csr.DstAddr
```
