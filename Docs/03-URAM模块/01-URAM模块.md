# 统一随机访问存储器 (URAM)

统一随机访问存储器 (Unified RAM, URAM) 是 RVTNG NPU 的片内存储系统，为所有功能单元提供共享的存储空间。

。

## 模块概述

URAM 模块位于 `src/main/scala/rvtng/uram/` 目录，主要文件包括：

| 文件 | 说明 |
|------|------|
| `UltraRAM.scala` | UltraRAM 基础实现 |
| `AdvURAM.scala` | 高级 URAM 抽象 |
| `Adv2R1WURAM.scala` | 高级 2 读 1 写 URAM |
| `Neo2R1WURAM.scala` | 新一代 2 读 1 写 URAM |
| `Neo1R1RWURAM.scala` | 新一代 1 读 1 读写 URAM |
| `Neo1RWURAM.scala` | 新一代 1 读写 URAM |
| `FakeURAM.scala` | 仿真用 Fake URAM |
| `SyncBar.scala` | 同步屏障 |
| `NeoSyncBar.scala` | 新一代同步屏障 |
| `NeoSyncBarChannel.scala` | 新一代同步屏障通道 |
| `GroupXBar.scala` | 分组交叉开关 |
| `NBBasicXBar.scala` | 无阻塞基本交叉开关 |
| `SwizzleAddr.scala` | 地址交换器 |
| `Util.scala` | URAM 工具函数 |

## URAM 接口定义

### 请求/响应接口

```scala
// URAM 请求
class AdvURAMReq(addrWidth: Int, idWidth: Int, dataWidth: Int) extends Bundle {
  val address = UInt(addrWidth.W)     // 地址
  val id = UInt(idWidth.W)            // 事务 ID
  val byteEnable = UInt((dataWidth/8).W)  // 字节使能
}

// URAM 读响应
class AdvURAMResp(addrWidth: Int, idWidth: Int, dataWidth: Int) extends Bundle {
  val valid = Bool()                  // 有效标志
  val id = UInt(idWidth.W)            // 事务 ID
  val data = UInt(dataWidth.W)        // 数据
}

// URAM 写响应
class AdvURAMWResp(addrWidth: Int, idWidth: Int, dataWidth: Int) extends Bundle {
  val id = UInt(idWidth.W)            // 事务 ID
}
```

## Neo1RWURAM 模块

### 模块说明

`Neo1RWURAM` 是新一代 URAM 实现，提供：

- 1 个读端口 0 (R0)
- 1 个读端口 1 (R1)
- 1 个读写端口 (W0)
- 支持无阻塞访问
- 内置同步机制

### 模块接口

```scala
class Neo1RWURAM(
  r0Port: Int,           // R0 端口数
  r1Port: Int,           // R1 端口数
  w0Port: Int,           // W0 端口数
  portsPerChannel: Int = 4,  // 端口/通道
  fifoSize: Int = 16,    // FIFO 大小
  bank: Int = 32,        // Bank 数量
  addrWidth: Int = 17,   // 地址位宽
  idWidth: Int = 1,      // ID 位宽
  dataWidth: Int = 64     // 数据位宽
) extends Module {
  val io = IO(new Bundle {
    // R0 端口
    val r0Req = Flipped(Vec(r0Port, Decoupled(new AdvURAMReq(...))))
    val r0Resp = Vec(r0Channel, Decoupled(Vec(portsPerChannel, ...)))

    // R1 端口
    val r1Req = Flipped(Vec(r1Port, Decoupled(new AdvURAMReq(...))))
    val r1Resp = Vec(r1Channel, Decoupled(Vec(portsPerChannel, ...)))

    // W0 端口
    val w0Req = Flipped(Vec(w0Port, Decoupled(new AdvURAMReq(...))))
    val w0Data = Input(Vec(w0Port, UInt(dataWidth.W)))
    val w0Resp = Vec(wChannel, Decoupled(Vec(portsPerChannel, ...)))
  })
}
```

### 模块结构

```
┌─────────────────────────────────────────────────────────┐
│                    Neo1RWURAM                          │
├─────────────────────────────────────────────────────────┤
│  R0 端口  │
│  ┌────┬────┬────┬────┐    ┌──────────────────┐        │
│  │ P0 │ P1 │ P2 │ ...│ ──>│ NeoSyncBar      │        │
│  └────┴────┴────┴────┘    └────────┬─────────┘        │
│  R1 端口  │                       │                    │
│  ┌────┬────┬────┬────┐    ┌───────┴───────┐        │
│  │ P0 │ P1 │ P2 │ ...│ ──>│  NBBasicXBar   │        │
│  └────┴────┴────┴────┘    └───────┬───────┘        │
│  W0 端口  │                       │                    │
│  ┌────┬────┬────┬────┐          │                    │
│  │ P0 │ P1 │ P2 │ ...│ ─────────┘                    │
│  └────┴────┴────┴────┘          │                    │
│                                   ▼                    │
│  ┌─────────────────────────────────────────────┐       │
│  │           UltraRAM Bank Array             │       │
│  │  ┌────┬────┬────┬────┬────┬────┬────┐ │       │
│  │  │ B0 │ B1 │ B2 │ ... │ B30│ B31│    │       │
│  │  └────┴────┴────┴────┴────┴────┴────┘ │       │
│  └─────────────────────────────────────────────┘       │
│                                   │                    │
│                                   ▼                    │
│  ┌─────────────────────────────────────────────┐       │
│  │              响应分发                     │       │
│  └─────────────────────────────────────────────┘       │
│                                   │                    │
│                                   ▼                    │
│  ┌─────────────────────────────────────────────┐       │
│  │           NeoSyncBar (响应)               │       │
│  └─────────────────────────────────────────────┘       │
└─────────────────────────────────────────────────────────┘
```

### 延迟分析

| 操作 | 延迟 (周期) | 说明 |
|------|-------------|------|
| 读延迟 | 7 | 3(输入交换)+2(URAM)+1(输出交换)+1(输出) |
| 写延迟 | 5 | 3(输入交换)+1(URAM)+1(输出) |

### 关键组件

#### RWReq 合并

将 R1 和 W0 请求合并为 RW 请求：

```scala
class RWReq extends Bundle {
  val data = UInt(dataWidth.W)
  val write = Bool()
  val ctrl = new AdvURAMReq(addrWidth, idWidth, dataWidth)
}
```

#### NBBasicXBar (无阻塞交叉开关)

无阻塞交叉开关，支持多个请求并发处理：

```scala
class NBBasicXBar(
  inCount: Int,           // 输入端口数
  outCount: Int,          // 输出端口数
  hashFn: T => UInt,      // 哈希函数
  gen: => T,              // 数据类型生成器
  portsPerChannel: Int = 4 // 端口/通道
) extends Module
```

#### UltraRAM Bank 阵列

多个 UltraRAM Bank 提供并行访问：

```scala
for(b <- 0 until bank) {
  val uram = Module(new UltraRAM1RW(2048, 64, b))
  uram.en0      := r0r1w0XBar.outFlit(b).valid
  uram.we0      := r0r1w0XBar.outFlit(b).bits.flit.write
  uram.be0      := r0r1w0XBar.outFlit(b).bits.flit.ctrl.byteEnable
  uram.wdata0   := r0r1w0XBar.outFlit(b).bits.flit.data
  uram.addr0    := r0r1w0XBar.outFlit(b).bits.flit.ctrl.address(addrWidth - 1, log2N)
  rawR0R1W0Resp(b).bits.data := uram.rdata0
}
```

## Neo2R1WURAM 模块

### 模块说明

`Neo2R1WURAM` 提供两个独立的读端口和一个写端口：

- R0: 独立读端口
- R1: 独立读端口
- W0: 写端口

### 模块接口

```scala
class Neo2R1WURAM(
  R0Port: Int,           // R0 端口数
  R1Port: Int,           // R1 端口数
  W0Port: Int,           // W0 端口数
  GroupCount: Int = 4,   // 组数量
  fifoSize: Int = 16,    // FIFO 大小
  N: Int = 16,          // 总端口数
  addrWidth: Int = 24,   // 地址位宽
  idWidth: Int = 1,      // ID 位宽
  dataWidth: Int = 64    // 数据位宽
) extends Module
```

## Neo1R1RWURAM 模块

### 模块说明

`Neo1R1RWURAM` 提供一个读端口和一个读写端口：

- R0: 读端口
- R1: 读写端口

### 模块接口

```scala
class Neo1R1RWURAM(
  R0Port: Int,           // R0 端口数
  R1Port: Int,           // R1 端口数
  W0Port: Int,           // W0 端口数
  GroupCount: Int = 4,   // 组数量
  fifoSize: Int = 16,    // FIFO 大小
  N: Int = 16,          // 总端口数
  addrWidth: Int = 24,   // 地址位宽
  idWidth: Int = 1,      // ID 位宽
  dataWidth: Int = 64    // 数据位宽
) extends Module
```

## UltraRAM 基础实现

### UltraRAM1RW

1 读 1 写 UltraRAM 实现：

```scala
class UltraRAM1RW(depth: Int, width: Int, bankId: Int) extends BlackBox {
  val en0 = IO(Input(Bool()))
  val we0 = IO(Input(Bool()))
  val be0 = IO(Input(UInt((width/8).W)))
  val wdata0 = IO(Input(UInt(width.W)))
  val addr0 = IO(Input(UInt(log2Ceil(depth).W)))
  val rdata0 = IO(Output(UInt(width.W)))
}
```

### 参数说明

| 参数 | 说明 |
|------|------|
| depth | 存储深度 |
| width | 数据位宽 |
| bankId | Bank ID (用于实例名) |

## NeoSyncBar 同步屏障

### 功能说明

同步屏障用于同步请求和响应，确保请求-响应匹配。

### 模块结构

```
请求流 → [FIFO] → [XBar] → 存储器 → [XBar] → [FIFO] → 响应流
           ↑                                    ↓
           └──────── 同步逻辑 ────────────────────┘
```

### 接口定义

```scala
class NeoSyncBar[T <: Data, U <: Data](
  portsPerChannel: Int,    // 端口/通道
  channelCount: Int,        // 通道数
  fifoSize: Int,           // FIFO 大小
  genT: => T,              // 请求类型
  genU: => U               // 响应类型
) extends Module {
  val io = IO(new Bundle {
    val srcStreamI = Flipped(Vec(channelCount * portsPerChannel, Decoupled(genT)))
    val srcStreamO = Vec(channelCount * portsPerChannel, Decoupled(genT))
    val dstStreamI = Flipped(Vec(channelCount, Decoupled(Vec(portsPerChannel, genU))))
    val dstStreamO = Vec(channelCount, Decoupled(Vec(portsPerChannel, genU)))
    val dstStreamOVld = Output(Vec(channelCount, Bool()))
  })
}
```

### 同步机制

1. **请求标记**: 每个请求携带源通道 ID
2. **响应匹配**: 响应根据源 ID 路由回原通道
3. **完成确认**: 确保所有通道完成

## GroupXBar 分组交叉开关

### 功能说明

将输入端口分组，组内进行交叉开关路由。

### 接口定义

```scala
class GroupXBar(
  inCount: Int,           // 输入端口数
  outCount: Int,          // 输出端口数
  hashFn: T => UInt,      // 哈希函数
  gen: => T,              // 数据类型生成器
  portsPerChannel: Int = 4 // 端口/通道
) extends Module
```

## NBBasicXBar 无阻塞交叉开关

### 功能说明

无阻塞交叉开关，支持并发访问不同 Bank。

### 工作原理

1. **地址哈希**: 根据地址计算 Bank 号
2. **端口分配**: 同一 Bank 的请求分配到不同端口
3. **冲突检测**: 检测 Bank 冲突
4. **流水线处理**: 流水线化处理提高吞吐量

### 哈希函数

```scala
// 地址哈希到 Bank
val bankIdx = address(log2Ceil(bank) - 1, 0)
```

## SwizzleAddr 地址交换

### 功能说明

支持多种地址交换模式，用于优化数据访问模式。

### 交换模式

| 模式 | 说明 |
|------|------|
| LINEAR | 线性地址 |
| INTERLEAVE | 交错访问 |
| STRIDED | 步长访问 |
| REVERSED | 反转地址 |

### 接口定义

```scala
class SwizzleAddr(addrWidth: Int, modeWidth: Int) extends Module {
  val io = IO(new Bundle {
    val addr = Input(UInt(addrWidth.W))
    val mode = Input(UInt(modeWidth.W))
    val swizzledAddr = Output(UInt(addrWidth.W))
  })
}
```

## FakeURAM 仿真模块

### 功能说明

用于仿真测试的 Fake URAM 实现。

### 特性

- 不需要真实 UltraRAM 资源
- 支持快速仿真
- 可配置延迟

## URAM 访问流程

### 读操作流程

```
1. 发送读请求
   uramRReq(i).valid := 1.B
   uramRReq(i).bits.address := addr
   uramRReq(i).bits.id := id

2. 等待同步屏障
   请求进入 NeoSyncBar

3. 通过交叉开关
   根据地址路由到对应 Bank

4. 访问 URAM
   读取数据

5. 响应返回
   原路返回，携带 ID

6. 响应同步
   通过同步屏障返回

7. 接收响应
   data := uramRResp(channel).bits(port).data
```

### 写操作流程

```
1. 发送写请求
   uramWReq(i).valid := 1.B
   uramWReq(i).bits.address := addr
   uramWReq(i).bits.byteEnable := 0xFF
   uramWData(i) := data

2. 等待同步屏障
   请求进入 NeoSyncBar

3. 通过交叉开关
   根据地址路由到对应 Bank

4. 写入 URAM
   写入数据

5. 写响应返回
   原路返回，携带 ID

6. 响应同步
   通过同步屏障返回
```

## 配置示例

### 小型配置

```scala
new Neo1RWURAM(
  r0Port = 4, r1Port = 4, w0Port = 4,
  portsPerChannel = 2, fifoSize = 8,
  bank = 16, addrWidth = 16,
  idWidth = 4, dataWidth = 64
)
```

### 中型配置 (默认)

```scala
new Neo1RWURAM(
  r0Port = 32, r1Port = 32, w0Port = 16,
  portsPerChannel = 4, fifoSize = 16,
  bank = 32, addrWidth = 20,
  idWidth = 8, dataWidth = 64
)
```

### 大型配置

```scala
new Neo1RWURAM(
  r0Port = 64, r1Port = 64, w0Port = 32,
  portsPerChannel = 8, fifoSize = 32,
  bank = 64, addrWidth = 24,
  idWidth = 12, dataWidth = 64
)
```

## 性能分析

### 理论带宽

```
理论带宽 = bank * dataWidth / cycle_time
         = 64 * 64 / 1
         = 4096 bits/cycle
```

### 实际带宽

```
实际带宽 = 理论带宽 × 利用率
```

### 冲突分析

| 冲突类型 | 影响 |
|----------|------|
| Bank 冲突 | 同 Bank 访问串行化 |
| 端口冲突 | 同端口访问串行化 |
| 通道冲突 | 可流水线处理 |

## 测试

### 单元测试

```bash
# 测试 Neo1RWURAM
make Neo1RWURAM

# 测试 Neo2R1WURAM
make Neo2R1WURAM

# 测试 FakeURAM
make FakeURAM
```

### 测试场景

- **并发读写**: 多端口并发访问
- **Bank 冲突**: 同 Bank 多访问
- **同步测试**: 请求-响应同步
- **压力测试**: 高负载测试

## 使用示例

### 读操作

```scala
// 发送读请求
when(uramRReq(0).ready) {
  uramRReq(0).valid := 1.B
  uramRReq(0).bits.address := 0x1000.U
  uramRReq(0).bits.id := 1.U
  uramRReq(0).bits.byteEnable := 0xFF.U
}

// 接收读响应
when(uramRResp(0).valid) {
  data := uramRResp(0).bits(0).data
  uramRResp(0).ready := 1.B
}
```

### 写操作

```scala
// 发送写请求
when(uramWReq(0).ready) {
  uramWReq(0).valid := 1.B
  uramWReq(0).bits.address := 0x2000.U
  uramWReq(0).bits.id := 2.U
  uramWReq(0).bits.byteEnable := 0xFF.U
  uramWData(0) := 0xDEADBEEF.U
}

// 接收写响应
when(uramWResp(0).valid) {
  uramWResp(0).ready := 1.B
}
```

## 最佳实践

### 优化 Bank 访问

1. **地址对齐**: 确保访问地址对齐
2. **分散访问**: 分散到不同 Bank
3. **批量访问**: 批量访问同一 Bank

### 减少冲突

1. **预取数据**: 预取减少等待
2. **重排数据**: 重排数据减少冲突
3. **使用多端口**: 利用多端口并行访问

### 同步管理

1. **限制未完成事务**: 控制未完成事务数
2. **使用流水线**: 流水线化提高吞吐量
3. **合理配置 FIFO**: 配置合适的 FIFO 大小
