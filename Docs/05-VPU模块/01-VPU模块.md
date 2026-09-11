# 向量处理单元 (NeoVec)

**位置**: `src/main/scala/rvtng/neovec/`

指令覆盖矩阵、运行方法和 RTL/cmodel 差异见 [Macro 指令功能测试](02-Macro指令功能测试.md)。

**状态**: ✅ 用中

## 参数

```scala
case class VecParams(
    vecBytes: Int = 32,         // 向量字节宽度
    uramParms: URAMParms = URAMParms(),
    tcsrBanks: Int = 8,         // TCSR Bank 数
    genCounts: Int = 4,         // 生成器数量
    sfuScale: Int = 2,         // 2 Vec Lane == 1 SFU Unit
)
```

## 核心文件

| 文件 | 说明 |
|------|------|
| `NeoVecTop.scala` | 顶层 |
| `VecCtrl.scala` | 控制器 |
| `VecALU.scala` | 算术逻辑单元 |
| `VecLdu.scala` / `VecStu.scala` | 加载/存储 |
| `VecElemCtrl.scala` | 逐元素操作 |
| `VecReduceCtrl.scala` / `VecReduceCtrlV2.scala` | 归约 |
| `VecElemReduceArray.scala` | 逐元素归约数组 |
| `VecUnaryArray.scala` | 一元运算数组 |
| `VecFPAddSubUnit.scala` | 浮点加减 |
| `VecMulUnit.scala` | 乘法 |
| `VecMaxMinUnit.scala` | 最大/最小 |
| `SFUUnit.scala` | 特殊函数 |
| `VecControlStatusRegisters.scala` | CSR |
| `LoopGenerator.scala` | 循环生成 |
| `VecConstant.scala` | 常量 |
| `VecBatchLooper.scala` | 批量循环 |
| `VecLaneCmdGen.scala` | 路道命令生成 |

## 接口

```scala
class NeoVecTop(params: VecParams) extends Module {
    private val uramPorts = params.vecBytes / 32

    // 内部模块
    val ctrl = Module(new VecCtrl(params)).io
    val lda = Module(new VecLdu(params)).io
    val ldb = Module(new VecLdu(params)).io
    val alu = Module(new VecALU(params)).io
    val stu = Module(new VecStu(params)).io
    val sb = Module(new InstScoreboard(16)).io
    val csr = Module(new VecControlStatusRegisters(params)).io

    val io = IO(new Bundle {
        val instReq = Flipped(Decoupled(new TensorInst()))
        val instResp = Decoupled(new TensorResp())
        val sbComp  = Decoupled(new ScoreboardComp())
    })
}
```

## 操作类型

VecElemCtrl 支持以下操作：

- 加减法
- 乘法
- 比较（大于、小于、等于）
- 最大/最小
- 一元运算（取反、绝对值等）
- 归约（求和、最大、最小等）

**注意**: `src/main/scala/rvtng/vpu/` 中的旧版 VPU 已废弃。
