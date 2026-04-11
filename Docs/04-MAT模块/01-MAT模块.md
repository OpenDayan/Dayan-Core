# 矩阵处理单元

**位置**: `src/main/scala/rvtng/neomat/`

**状态**: ✅ 用中

## 参数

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
  busWriteChannel: Int = 2, // 写总线通道数
)
```

## 核心文件

| 文件 | 说明 |
|------|------|
| `MatTop.scala` | 顶层 |
| `MatExec.scala` | 矩阵执行 |
| `MatTaskGen.scala` | 任务生成 |
| `MatProducerTaskGen.scala` | 生产任务生成 |
| `MatConsumerTaskGen.scala` | 消费任务生成 |
| `MatPostProcess.scala` | 后处理 |
| `MatPostProcessTaskGen.scala` | 后处理任务生成 |
| `MemLoadTaskIssue.scala` | 内存加载任务分发 |
| `MemStoreTaskIssue.scala` | 内存存储任务分发 |
| `TileRegisters.scala` | Tile 寄存器 |
| `Scoreboard.scala` | 计分板 |
| `ControlStatusRegisters.scala` | CSR |

## 接口

```scala
class MatTop(params: MatParams) extends Module {
  val io = IO(new Bundle {
    val instReq = Flipped(Decoupled(new TensorInst()))
    val instResp = Decoupled(new TensorResp())
    val sbComp  = Decoupled(new ScoreboardComp())
  })
}
```

**注意**: `src/main/scala/rvtng/mat/` 中的旧版 MAT 已废弃。
