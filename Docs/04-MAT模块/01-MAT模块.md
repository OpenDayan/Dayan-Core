# 矩阵处理单元

**位置**: `src/main/scala/rvtng/neomat/`

**状态**: 使用中。GEMM、MMA、Conv2D 和 Conv2DA 均通过 `MatTaskGen` 调度。

## 参数

```scala
val params = MatParams(
  // TCSR 位宽独立于 URAM 地址位宽
  tcsr = MatTcsrParams(mnkWidth = 20, strideWidth = 20, convCtrlWidth = 8),
  uramParms = URAMParms(), // addrWidth 由 URAM 派生，当前为 21

  // 存驻比 (驻留 Tile 数量)
  sM = 2,  // M 方向驻留 Tile 数
  sN = 2,  // N 方向驻留 Tile 数
  sK = 16, // K 方向驻留 Tile 数

  // 运算器尺寸 (Tile 大小)
  cM = 16, // M 方向 Tile 大小
  cN = 8,  // N 方向 Tile 大小
  cK = 32, // K 基准载荷字节数，逻辑元素分组由运算 class 决定

  // 内部精度：累加器
  wE = 9,  // 指数位宽
  wF = 25  // 尾数位宽
)
```

`MNKWidth` 从 `tcsr.mnkWidth` 派生。GEMM 和 Conv 的尺寸 TCSR 与任务字段均为逻辑末下标（尺寸减一）；`0` 表示长度 1。通道宽度从 URAM 派生，A/B 读端口数可通过 `aReadPorts/bReadPorts` 指定；完整参数见 `MatParameters.scala`。

## 核心文件

| 文件 | 说明 |
|------|------|
| `MatTop.scala` | 解码、GEMM 到统一任务的映射、后端连接 |
| `MatTask.scala` | 统一任务、各子任务描述和数据类型定义 |
| `MatTaskInterfaces.scala` | load、calc、post-process 命令及 producer 应答 |
| `MatTaskGen.scala` | GEMM/卷积共用的任务分发 |
| `MatAProducerTaskGen.scala` / `MatBProducerTaskGen.scala` | A/B 加载任务、tile 分配与回收 |
| `MatConsumerTaskGen.scala` | 计算调度、tile 复用和释放 |
| `MatPostProcessTaskGen.scala` | C 地址、累加和写回任务生成 |
| `MatLoopGenerator.scala` | 各任务生成器共用的循环和边界计算 |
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
├── MatTaskGen
│   ├── MatAProducerTaskGen
│   ├── MatBProducerTaskGen
│   ├── MatConsumerTaskGen
│   └── MatPostProcessTaskGen
├── MatExec
│   ├── MatTileRegisters × 2
│   ├── MatScaleRegisters × 2
│   └── DPArrayTop（rvtng.fpmath.DPArray）
├── MatPostProcess → PipelinedSignedFPAdder
├── MatTileReadTaskIssue × 2（A/B）
├── MatScaleReadTaskIssue × 2（A/B scale）
├── MatCReadTaskIssue
└── MatCWriteTaskIssue
```

四个子任务生成器共用 `MatLoopGenerator`；tile 和 scale 存储使用 `SRAMTemplate`。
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
