# PartialURAM 模块文档

## 概述

`PartialURAM` 是一个多通道部分 UltraRAM 控制器，为 RISC-V 向量加速器提供高效的内存访问。它支持多个并发访问通道，具有仲裁、同步和基于信用的流控机制。

## 架构

```
┌─────────────────────────────────────────────────────────────────────────┐
│                          PartialURAM                                    │
├─────────────────────────────────────────────────────────────────────────┤
│                                                                         │
│  输入通道 (10 个通道)                                                   │
│  ┌───────────────────────────────────────────────────────────────┐    │
│  │ iface[0]  - SyncBar - req/resp (8 端口, 32B)                 │    │
│  │ iface[1]  - SyncBar - req/resp (8 端口, 32B)                 │    │
│  │ iface[2]  - SyncBar - req/resp (1 端口, 32B, 仅写)          │    │
│  │ iface[3]  - SyncBar - req/resp (1 端口, 32B, 仅读)          │    │
│  │ iface[4]  - SyncBar - req/resp (2 端口, 32B)                 │    │
│  │ iface[5]  - SyncBar - req/resp (2 端口, 32B, 仅写)          │    │
│  │ iface[6]  - SyncBar - req/resp (1 端口, 32B)                 │    │
│  │ iface[7]  - SyncBar - req/resp (1 端口, 32B)                 │    │
│  │ iface[8]  - SyncBar - req/resp (2 端口, 32B, 仅写)          │    │
│  │ iface[9]  - SyncBar - req/resp (1 端口, 64B)                 │    │
│  └───────────────────────────────────────────────────────────────┘    │
│                                 │                                       │
│                                 ▼                                       │
│                      ┌─────────────────────┐                            │
│                      │                     │                            │
│                      │  32 个 URAM Bank    │ (UltraRAM1RW, 2周期延迟)  │
│                      │  (每个 48KB)        │                            │
│                      │                     │                            │
│                      └─────────────────────┘                            │
│                                                                         │
└─────────────────────────────────────────────────────────────────────────┘
```

## 核心组件

### 1. SyncBar（同步屏障）

每个通道的同步模块，具有基于信用的流控：

- **输入**: 通道请求 (`URAMReq`)，带 ID 跟踪
- **输出**: Bank 并行请求 (`URAMInternReq`)，Bank 选择信号
- **关键特性**:
  - 信用计数器用于跟踪进行中的请求
  - 路由队列、响应信息和数据队列
  - 同步响应组装（等待所有子请求完成）

### 2. MultiStageArbiter（多阶段仲裁器）

多阶段仲裁，处理来自不同端口的请求：

- **配置**: `Seq(8, 8)` - 两阶段，每阶段扇入为 8
- **操作**: 基于轮转仲裁对请求进行优先级排序
- **输出**: 每个 Bank 授予一个请求

### 3. UltraRAM1RW

底层存储 Bank（EMU 使用 DPI，其他目标使用 XS-SRAM）：

- **数据宽度**: 256 位（32 字节）
- **深度**: `uramBankSize / uramWord = 1536` (48KB / 32B)
- **容量组织**: `32*48KB`
- **延迟**: 2 周期
- **寻址**: 字节（偏移 + Bank 选择 + 对齐）

### 4. 基于信用的流控

每个 Bank 有一个 3 信用 FIFO：
- 请求被接受时分配信用
- 响应被消耗时返回信用
- 防止管道溢出

## 接口

### 输入 Bundle (`io.ifs`)

每个通道的 `URAMIf` 的 `MixedVec`（共 10 个通道）：

```scala
val io = IO(new Bundle {
    val ifs = MixedVec(channels.map(iter => Flipped(new URAMIf(iter))))
})
```

### `URAMIf` 结构

```scala
class URAMIf(val params: URAMChannelParms) extends Bundle {
    val a = Decoupled(new URAMReq(params))    // 请求通道
    val d = Flipped(Decoupled(new URAMResp(params)))  // 响应通道
}
```

### `URAMReq` 结构

```scala
class URAMReq(val params: URAMChannelParms) extends Bundle {
    val id = UInt(params.idWidth.W)           // 事务 ID
    val port = Vec(params.portCount, Valid(new Bundle {
        val address     = UInt(params.uramParams.addrWidth.W)
        val byteEnable  = UInt(params.portBytes.W)
        val writeEnable = Option(Bool())      // 仅用于 RW 通道
        val data        = Option(UInt((params.portBytes * 8).W))
    }))
}
```

### `URAMResp` 结构

```scala
class URAMResp(val params: URAMChannelParms) extends Bundle {
    val id   = UInt(params.idWidth.W)
    val data = Option(Vec(params.portCount, UInt((params.portBytes * 8).W)))
}
```

## 默认配置

| 通道 | 名称 | 端口数 | 字节/端口 | 可读 | 可写 | 描述 |
|------|------|--------|-----------|------|------|------|
| 0 | Mat A | 8 | 32 | ✓ | ✗ | 矩阵 A 输入 |
| 1 | Mat B | 8 | 32 | ✓ | ✗ | 矩阵 B 输入 |
| 2 | Mat C Load | 1 | 32 | ✗ | ✓ | 矩阵 C 加载（写） |
| 3 | Mat C Store | 1 | 32 | ✓ | ✗ | 矩阵 C 存储（读） |
| 4 | DMA Load | 2 | 32 | ✓ | ✗ | DMA 加载通道 |
| 5 | DMA Store | 2 | 32 | ✗ | ✓ | DMA 存储通道 |
| 6 | Vec Load A | 1 | 32 | ✓ | ✗ | 向量加载 A |
| 7 | Vec Load B | 1 | 32 | ✓ | ✗ | 向量加载 B |
| 8 | Vec Store CE | 2 | 32 | ✗ | ✓ | 向量存储自定义元素 |
| 9 | Direct Load/Store | 1 | 64 | ✓ | ✓ | 直接访问通道 |

**容量组织**: `32*48KB`
**总容量**: 1536KB（1.5MiB，此处 1KB = 1024B）
**地址宽度**: `log2Ceil(32*48*1024) = 21` 位（字节寻址）

## 时序特性

| 组件 | 延迟（周期） |
|------|--------------|
| SyncBar 请求路径 | 2 |
| SyncBar 响应路径 | 2 |
| MultiStageArbiter | 1 + 阶段数 |
| UltraRAM1RW 读取 | 2 |
| 信用 FIFO | 1（吞吐量） |

**总读取延迟**: 约 10+ 周期

## 地址映射

地址被拆分为几个字段（以默认配置 log2Bank=6 为例）：

```
┌─────────────────────────┬────────────────────────┬─────────────┬───┐
│     高位地址            │   Bank 选择 (6-bit)    │ Sub-Bank    │ 0 │
│   (addrWidth-1:9)      │       (8:3)            │ (2:log2PB)  │   │
└─────────────────────────┴────────────────────────┴─────────────┴───┘
```

其中 `log2PB = log2(portBytes/8)`

### 详细说明

1. **低位对齐（bit 2:0）**:
   - 固定为 0，保证 8 字节对齐（UltraRAM 的最小访问粒度）

2. **Sub-Bank（bit [log2PortBytes-1:3]）**:
   - 由 `bankPartialId` 决定，指示端口内的第几个子-Bank
   - 对于 portBytes=32（4 个 8-byte 子-Bank），这是 bit[4:3]
   - 对于 portBytes=8（1 个 8-byte 子-Bank），这部分为空

3. **Bank 选择（bit [log2Bank+2:log2PortBytes+3]）**:
   - **固定 6 位**（默认配置），用于选择 64 个 Bank 中的一个
   - 位置由 `log2PortBytes` 决定

4. **高位地址（bit [addrWidth-1:log2Bank+log2PortBytes+3]）**:
   - 剩余的高位地址，用于访问更大地址空间

### 对齐要求

- **地址必须对齐到端口字节宽度**
  - 对于 `portBytes = 8`: 低 3 位（bit 2:0）必须为 0
  - 对于 `portBytes = 32`: 低 5 位（bit 4:0）必须为 0
  - 对于 `portBytes = 64`: 低 6 位（bit 5:0）必须为 0

- **PortBytes 不能小于 8**
  - 这是 UltraRAM 的最小访问粒度

### 示例

假设地址 `0x1234`（十六进制）：
- 二进制：`0001 0010 0011 0100`
- 对于 portBytes=32（需要低 5 位为 0）：
  - 不对齐，因为低 5 位是 `10100`
- 对于 portBytes=8（需要低 3 位为 0）：
  - 低 3 位是 `100`，仍然不对齐
- 正确对齐的地址（如 `0x1240`）：
  - 二进制：`0001 0010 0100 0000`（低 5 位为 0）

## 仲裁逻辑

每个 Bank 都有一个专用的 MultiStageArbiter。请求按 Bank 过滤：

1. 检查请求的 `address` 是否映射到此 Bank
2. 如果匹配，转发到仲裁器
3. 仲裁器授予一个请求/周期（如果就绪）
4. 信用机制防止溢出

## 流控

### 请求路径
1. 客户端通过 `io.ifs[k].a` 发送请求（当就绪时）
2. SyncBar 将请求拆分为 `portBank` 个子请求
3. 每个子请求被路由到相应 Bank 的仲裁器
4. 仲裁器授权并发送到 UltraRAM1RW

### 响应路径
1. UltraRAM1RW 输出数据（2 周期后）
2. 数据进入信用 FIFO（3 个条目）
3. 响应通过源 ID 路由回发起的 SyncBar
4. SyncBar 等待所有子响应
5. 完整响应通过 `io.ifs[k].d` 发送到客户端

## 关键设计决策

1. **Bank 交错**: 多个 Bank 支持并行访问，减少争用
2. **每个 Bank 独立仲裁器**: 消除跨 Bank 仲裁瓶颈
3. **基于信用的流控**: 简单的背压机制，防止管道停顿
4. **基于 RAM 的响应路由**: 基于源 ID 的 O(1) 响应路由
5. **固定阶段**: 可配置仲裁阶段（默认：Seq(8, 8)）

## 使用示例

```scala
// 使用默认配置创建 PartialURAM
val uram = PartialURAM(
    uramIfs,
    stages = Seq(8, 8)
)

// 示例：发送读请求
uram.io.ifs(0).a.valid := true
uram.io.ifs(0).a.bits.id := 5.U
uram.io.ifs(0).a.bits.port(0).valid := true
uram.io.ifs(0).a.bits.port(0).bits.address := 0x1000.U
uram.io.ifs(0).a.bits.port(0).bits.byteEnable := 0xFFFFFFFF.U

// 接收响应
when(uram.io.ifs(0).d.valid) {
    // 读取 uram.io.ifs(0).d.bits.data
}
```

## 参数

### URAMParms

```scala
case class URAMParms(
    val uramWord: Int = 32,             // Bank 字宽（32B）
    val uramBank: Int = 32,             // Bank 数量
    val uramBankSize: Int = 1536 * 32,  // 每个 Bank 48KB
    val implTarget: String = "ASIC"
)
```

### URAMChannelParms

```scala
case class URAMChannelParms(
    val portCount: Int = 1,       // 通道中的端口数
    val portBytes: Int = 32,      // 每端口字节数（对齐）
    val uramParams: URAMParms = URAMParms(),
    val readable: Boolean = true,
    val writeable: Boolean = true,
    val idWidth: Int = 4,         // 事务 ID 宽度
    val fifoSize: Int = 8,        // SyncBar 响应队列大小
    val earlyDeallocate: Boolean = false  // 早期释放优化
)
```

## 测试考虑

1. **地址对齐**: 所有请求必须对齐到 `portBytes`
2. **Bank 争用**: 多个请求到同一个 Bank 会引起仲裁延迟
3. **信用溢出**: 最大进行中事务数 = 每通道 `fifoSize`
4. **多 Bank 访问**: 跨越多个 Bank 的请求被并行处理
5. **响应顺序**: 响应按原始请求顺序返回（每通道）

## 相关文件

- 实现: `src/main/scala/rvtng/neouram/PartialURAM.scala`
- 关联模块:
  - `SyncBar`: `src/main/scala/rvtng/neouram/SyncBar.scala`
  - `MultiStageArbiter`: `src/main/scala/rvtng/neouram/MultiStageArbiter.scala`
  - `UltraRAM1RW`: `src/main/scala/rvtng/uram/UltraRAM.scala`
