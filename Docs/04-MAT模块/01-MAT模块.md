# 矩阵处理单元

**位置**: `src/main/scala/rvtng/neomat/`

**状态**: 使用中。GEMM、MMA、Conv2D 和 Conv2DA 均通过 `ConvTaskGen` 调度。

## 参数

```scala
case class MatParams(
  // 地址位宽
  val addrWidth: Int = URAMParms().addrWidth,
  val MNKWidth: Int = 16,

  // 存驻比 (驻留 Tile 数量)
  sM: Int = 2,  // M 方向驻留 Tile 数
  sN: Int = 2,  // N 方向驻留 Tile 数
  sK: Int = 16, // K 方向驻留 Tile 数

  // 运算器尺寸 (Tile 大小)
  cM: Int = 16, // M 方向 Tile 大小
  cN: Int = 8,  // N 方向 Tile 大小
  cK: Int = 32, // K 方向 Tile 大小

  // 内部精度：累加器
  wE: Int = 9,  // 指数位宽
  wF: Int = 25, // 尾数位宽

  // 总线参数
  busChannel: Int = 8,      // 读总线通道数
  channelWidth: Int = 32,   // 每个通道的字节数
  busWriteChannel: Int = 4, // 写总线通道数
)
```

## 核心文件

| 文件 | 说明 |
|------|------|
| `MatTop.scala` | 解码、GEMM 到统一任务的映射、后端连接 |
| `ConvTask.scala` | 统一任务、各子任务描述和数据类型定义 |
| `MatTaskInterfaces.scala` | load、calc、post-process 命令及 producer 应答 |
| `ConvTaskGen.scala` | GEMM/卷积共用的任务分发 |
| `ConvAProducerTaskGen.scala` / `ConvBProducerTaskGen.scala` | A/B 加载任务、tile 分配与回收 |
| `ConvConsumerTaskGen.scala` | 计算调度、tile 复用和释放 |
| `ConvPostProcessTaskGen.scala` | C 地址、累加和写回任务生成 |
| `ConvLoopGenerator.scala` | 各任务生成器共用的循环和边界计算 |
| `MatExec.scala` | payload/scale 完成汇合、阵列驱动和结果收集 |
| `MatTileRegisters.scala` / `MatScaleRegisters.scala` | payload 和 scale 存储 |
| `MatOperandPacker.scala` | 运算数格式转换 |
| `MatPostProcess.scala` | C 读取、累加、写回及同地址冲突管理 |
| `MatMemLoadTaskIssue.scala` | A/B、scale、C 三类读请求及地址检查流水 |
| `MatMemStoreTaskIssue.scala` | C 写请求和地址检查 |
| `MatControlStatusRegisters.scala` | MAT TCSR 和 context |

## MatTop 实例关系

```text
MatTop
├── MatControlStatusRegisters → ControlStatusRegistersCore
├── InstScoreboard（rvtng.utils）
├── ConvTaskGen
│   ├── ConvAProducerTaskGen
│   ├── ConvBProducerTaskGen
│   ├── ConvConsumerTaskGen
│   └── ConvPostProcessTaskGen
├── MatExec
│   ├── MatTileRegisters × 2
│   ├── MatScaleRegisters × 2
│   └── DPArrayTop（rvtng.fpmath.DPArray）
├── MatPostProcess → PipelinedSignedFPAdder
├── MatMemLoadTaskIssue × 2（A/B）
├── MatScaleLoadTaskIssue × 2（A/B scale）
├── MatCReadTaskIssue
└── MatMemStoreTaskIssue
```

四个子任务生成器共用 `ConvLoopGenerator`；tile 和 scale 存储使用 `SRAMTemplate`。
六个 URAM 通道各有 `URAMAccessChecker` 和顶层输出 FastQueue，三个读模块还在检查器前缓存请求及其 `uramRange`。
`MatTestTop` 是保留的仿真/RTL 生成入口，在 `MatTop` 外连接 `PartialURAM`。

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

旧版 `rvtng.mat`、独立 GEMM TaskGen、MAT/conv owner 路由及 NeoMat 的 `.scalad` 备份已删除。
共用命令类型保留在 `MatTaskInterfaces.scala`，不再依赖旧任务生成器文件。
