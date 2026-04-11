# DMA 模块

**位置**: `src/main/scala/rvtng/dma/`

**状态**: ✅ 用中

## 参数

```scala
case class DMAParams(
  addressBits: Int = 48,           // 外部存储地址位宽
  dataBits: Int = 512,             // 数据位宽
  sourceBits: Int = 9,             // 源 ID 位宽
  sinkBits: Int = 4,               // 目标 ID 位宽
  tcsrBanks: Int = 8,              // TCSR Bank 数量
  transposeLog2CNSize: Int = 3,     // 转置参数
  byteType: UInt = UInt(8.W),     // 字节类型
  uramAddrBits: Int = 20,          // URAM 地址位宽
  uramPortPerChannel: Int = 4,     // URAM 端口/通道
  dmaIQSize: Int = 32              // 指令队列大小
)
```

## 核心文件

| 文件 | 说明 |
|------|------|
| `DMATop.scala` | 顶层 |
| `DMAParams.scala` | 参数定义 |
| `DMAControlStatusRegisters.scala` | CSR |
| `DMAIssueQueue.scala` | 指令队列 |
| `DMATaskGen.scala` | 任务生成器 |
| `DMAGroupReqSpilt.scala` | 分组请求拆分 |
| `DMAReorderTransposeBuffer.scala` | 重排转置缓冲 (ROTB) |
| `DMATLReader.scala` | TileLink 读 |
| `DMATLWriter.scala` | TileLink 写 |
| `DMAURAMReader.scala` | URAM 读 |
| `DMAURAMWriter.scala` | URAM 写 |
| `DMAPublicWriter.scala` | 公共写 |

## 接口

```scala
class DMATop(params: DMAParams, useAxi: Boolean) extends Module {
  val io = IO(new Bundle {
    // 指令接口
    val instReq = Flipped(Decoupled(new TensorInst()))
    val instResp = Decoupled(new TensorResp())
    val sbComp  = Decoupled(new ScoreboardComp())

    // URAM 接口
    val uramRReq  = Vec(uramPort, Decoupled(new AdvURAMReq(...)))
    val uramRResp = Flipped(Vec(uramChannel, Decoupled(...)))
    val uramWReq  = Vec(uramPort, Decoupled(new AdvURAMReq(...)))
    val uramWData = Output(Vec(uramPort, UInt(64.W)))
    val uramWResp = Flipped(Vec(uramChannel, Decoupled(...)))

    // 总线接口 (AXI4 或 TileLink)
    val axi4 = if(useAxi) Some(IO(new AXI4Bundle(axi4Parms))) else None
    val tlRd = if(!useAxi) Some(IO(new TLBundle(tlParms))) else None
    val tlWr = if(!useAxi) Some(IO(new TLBundle(tlParms))) else None
  })
}
```

## 数据流

### DRAM → URAM

```
DRAM → TileLink Reader → ROTB → URAM Writer → URAM
```

### URAM → DRAM

```
URAM → URAM Reader → ROTB → TileLink Writer → DRAM
```

### URAM → URAM

```
URAM (源) → URAM Reader → ROTB → URAM Writer → URAM (目标)
```

## 指令类型

| 指令 | 说明 |
|------|------|
| DMA_CONFIG | 配置 DMA 参数 |
| DMA_COPY_DRAM_TO_URAM | DRAM → URAM |
| DMA_COPY_URAM_TO_DRAM | URAM → DRAM |
| DMA_COPY_URAM_TO_URAM | URAM → URAM |

## 延迟

| 操作 | 延迟 (周期) |
|------|-------------|
| URAM 读 | 5-7 |
| URAM 写 | 5-7 |
| DRAM 读/写 | 50-200 |

## 测试

```bash
make DMATestTop
```
