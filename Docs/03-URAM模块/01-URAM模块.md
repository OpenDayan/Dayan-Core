# URAM 模块

## 当前状态

| 模块 | 位置 | 状态 |
|------|------|------|
| PartialURAM | `src/main/scala/rvtng/neouram/` | ✅ 用中 |
| Neo1RWURAM / Neo2R1WURAM | `src/main/scala/rvtng/uram/` | ⚠️ 保留中，逐步废弃 |

## NeoURAM (`src/main/scala/rvtng/neouram/`)

### 核心文件

| 文件 | 说明 |
|------|------|
| `PartialURAM.scala` | 部分 URAM 控制器，支持多端口访问 |
| `MultiStageArbiter.scala` | 多阶段仲裁器 |
| `SyncBar.scala` | 同步屏障 |

### 参数

```scala
case class URAMParms(
    val uramWord: Int = 32,             // Bank 字宽（32B）
    val uramBank: Int = 32,             // Bank 数量
    val uramBankSize: Int = 1536 * 32,  // 每个 Bank 48KB
    val implTarget: String = "ASIC"
) {
    val uramSize = uramBank * uramBankSize
    val addrWidth = log2Ceil(uramSize)  // 21 位，字节寻址
}
```

**默认容量组织**: `32*48KB`，总容量为 1536KB（1.5MiB）。

## 传统 URAM (`src/main/scala/rvtng/uram/`)

保留中的核心文件：

| 文件 | 说明 |
|------|------|
| `Neo1RWURAM.scala` | 1 读 1 写 URAM |
| `Neo2R1WURAM.scala` | 2 读 1 写 URAM |
| `GroupXBar.scala` | 分组交叉开关 |
| `NeoSyncBar.scala` | 同步屏障 |
| `NBBasicXBar.scala` | 无阻塞交叉开关 |

## 接口

```scala
class AdvURAMReq(addrWidth: Int, idWidth: Int, dataWidth: Int) extends Bundle {
  val address = UInt(addrWidth.W)
  val id = UInt(idWidth.W)
  val byteEnable = UInt((dataWidth/8).W)
}

class AdvURAMResp(addrWidth: Int, idWidth: Int, dataWidth: Int) extends Bundle {
  val valid = Bool()
  val id = UInt(idWidth.W)
  val data = UInt(dataWidth.W)
}
```

## 地址映射

NeoURAM 支持多种地址映射模式：
- **Bank 交错**：连续地址映射到不同 Bank，提高并行度
- **Channel 分区**：不同 Channel 拥有独立的地址空间

## 数据流控制

MultiStageArbiter 使用基于信用（credit）的流控机制管理等待队列，防止管道溢出。

PartialURAM 支持多通道仲裁，读写请求通过仲裁器路由到对应的 URAM Bank 或通道。

## 延迟

| 操作 | 延迟 (周期) |
|------|-------------|
| 读 | ~7 |
| 写 | ~5 |
