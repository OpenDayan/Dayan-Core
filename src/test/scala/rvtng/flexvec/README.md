# FlexVec 高层测试编写说明

本目录的高层 workload 测试固定分成四类，每个测试及其 workload 放在同一个 Scala 文件中：

| 测试 | 作用 |
| --- | --- |
| `FlexVecInstructionThroughputSpec.scala` | FlexVec 指令类别覆盖、FP/混合 ALU 吞吐、SparseMem 基础流量 |
| `FlexVecAttentionSpec.scala` | D=128/256 的 eight-row Online-Softmax Attention 正确性与吞吐 |
| `FlexVecActivationSpec.scala` | 激活函数；目前覆盖 SiLU |
| `FlexVecRadixSortSpec.scala` | FP32 Top-K radix histogram、prefix-scan 和最终选择 |

`VecALUSpec`、`VecLSUSpec`、`SparseMemSpec` 等文件仍是模块级单元测试，不应与上述端到端 workload 合并。

`FlexVecInstructionFunctionalSpec` 通过完整 `FlexVecTop` 执行指令并检查 URAM 结果。
其中转换类包含全部 8×5 个操作码/`rm` 组合，以及 MXFP4/MXFP8 混合执行场景。
可用 `RVTNG_FLEXVEC_FUNCTIONAL_FILTER=convert.` 单独运行这些 ChiselSim 场景；
MXFP 输出布局和模块级覆盖见 [ALU 测试文档](../../../../../Docs/09-FlexVec/ALU测试文档.md)。

公共代码只放在 `FlexVecTestBuilder.scala`。不要再为单个算子创建 `*TestSupport.scala`。算子特有的布局、输入生成、期望值和性能门槛应留在对应测试文件中。

## 公共接口

`FlexVecTestBuilder` 提供：

- `KernelInst`：一条带名称的 32-bit FlexVec 指令和 64-bit data payload；
- `KernelProgram`：静态指令、最大 Clock-Hands age、控制流和期望动态执行数；
- `ClockHandsBuilder`：用逻辑 `ClockReg` 自动计算 `vrs1/vrs2` age；
- `Task`：task base、slot、坐标、iterator base/stride 和 URAM channel stride；
- `UramModel`、`SparseMemModel`：端到端测试使用的内存模型；
- `runWorkload`：统一驱动 task、取指、URAM/SparseMem 请求和响应，并收集 PMU 数据。

常用 builder 方法包括 `load`、`store`、`g2vBroadcast32`、`fpBinary`、`intBinary`、`shift`、`sfu`、`eru`、`convert`、`compare`、`mux`、`shuffle*` 和 `sparseAtomic*`。

不要手工计算 Clock-Hands age。例如：

```scala
val builder = new ClockHandsBuilder
val x = builder.load("x", queue = 0, selector = 0, address = 0L)
val one = builder.g2vBroadcast32("one", queue = 1, floatBits(1.0f))
val y = builder.fpBinary("x+1", func5 = 0, queue = 0, x, one)
builder.store("y", selector = 1, y, address = 0x100L)
val kernel = builder.result()
```

`g2vBroadcast32` 使用指令 data payload 和本地 broadcast，不访问 URAM。常数应优先通过这个接口进入 VecRF。SiLU 的 `-log2(e)` 和 `1.0` 就采用这种方式。

## 循环选择

简单固定次数循环必须优先使用 FlexVec 自带的结构化 loop：

```scala
val builder = new ClockHandsBuilder
val source = builder.g2vBroadcast32("one", queue = 1, value = 1)
var result = source
builder.loop(iterations = 16) {
  result = builder.intBinary("add", queue = 0, func8 = 0x04, result, source)
}
val kernel = builder.result()
```

程序中只保存一份 loop body。`KernelProgram` 自动生成 vFork 的 `pro0/pro1/loop/epi1/epi0` 边界，`runWorkload` 自动设置 `dim0 = iterations - 1`，并检查动态执行指令数。

Clock-Hands age 会在每次迭代继续前进。循环不变量应放在循环体不写的 queue；
跨迭代递推值应使用 age 0 的最新结果。不要在循环体中引用同一写 queue 里较老的
prologue 值，否则第二次迭代开始后它不再表示原来的寄存器。

循环中的 URAM/SparseMem 地址通过 iterator stride 前进：

```scala
Task(
  base = taskBase,
  slotId = slot,
  d2 = task,
  d3 = 0,
  vBases = Vector(inputBase, outputBase, 0L, 0L),
  vDim0Strides = Vector(vectorStride, vectorStride, 0L, 0L)
)
```

当一个 kernel 需要多个循环区间、或退出条件依赖标量状态时，可以使用 `dynamicLoop`。它会生成标量 counter/limit/step、标量 add 和回跳分支。固定、单区间循环不要使用动态分支，因为每次迭代会多执行两条标量指令。

固定五段控制流的 `Dim0` 是内层，`Dim1` 是外层，两者均按次数减一编码。
令 `B` 为 VFork 已折入 `d2..d5` 的线程基址，各段的 iterator 地址为：

| 段 | Iterator 地址 |
| --- | --- |
| prologue0 / epilogue0 | `B` |
| prologue1 / epilogue1 | `B + d1 * Dim1Stride` |
| loop | `B + d0 * Dim0Stride + d1 * Dim1Stride` |

退出内层循环时先恢复本轮外层基址，再进入 epilogue1；退出外层循环时先恢复
线程基址，再进入 epilogue0。即使 loop 为空或维度为零，也不能把循环的末值或
`dim + 1` 偏移带入 epilogue。`gets/getv` 与普通 LSU 使用相同的地址语义。
五段嵌套测试可使用 `NestedLoopFlow(pro0End, pro1End, loopEnd, epi1End, dim0, dim1)`；
epilogue0 的结束边界取程序长度。

`VecGroupThreadControllerSpec` 的并行回归覆盖 31 种非空段组合、四种维度配置、
全部 s/v selector、64 位地址回绕，以及取指、发射和任务响应背压。每个场景连续
提交任务而不复位。完整 `FlexVecTop` 的 `vec_loop_test` 回归移植汇编 Case 4，
将 loop、epilogue1、epilogue0 的写入都接到同一个非零步长 iterator，检查全部
lane、请求地址、请求数和周围哨兵；另覆盖双线程、线程槽复用、延迟响应及不复位重跑。
共享测试参数每向量为 256B，因此该回归放大了汇编中的地址间隔，避免向量重叠。

```bash
RVTNG_CHISELSIM_JOBS=8 ./mill --no-server test.testOnly rvtng.flexvec.VecGroupThreadControllerSpec
RVTNG_CHISELSIM_JOBS=8 ./mill --no-server test.testOnly rvtng.flexvec.FlexVecInstructionFunctionalSpec -- -z vec_loop_test
```

Attention 当前包含“先求 max、再求 probability/sum”两个有先后依赖的 slice pass，而硬件静态控制流只提供一个 loop 区间，因此暂时保留必要展开。新增展开时必须写明不能使用结构化 loop 的原因，并对 `kernel.length` 设置上限。

### 动态分支退出计数

`executedInsts` 包含导致任务退出的分支本身。`VecGroupThreadController` 在收到本线程
的标量完成响应时统一加一，分支目标只决定下一 PC；负目标和 `target >= instCount`
都不应跳过计数，也不能把未执行的保护指令算进去。

`VecGroupSpec` 的 `count dynamic branches` 使用真实 Scalar ALU、LSU 和 TaskResp，
以 IQ512、8 线程、64 lane 的单个 VecGroup 重建六条动态程序：两条 G2S、一条 S2U、
PC3 的 BEQ，以及两条保护指令。偏移 -4/+3/+4 对应 -1/6/7，退出时预期均为 4；
偏移 +2 的范围内跳转预期为 5，不跳转预期为 6。覆盖 1/17 周期 URAM 响应、
不复位重跑、64 位写回、保护区和完成后 16 个 quiet 周期。控制器级测试另外独立
统计实际请求握手，并检查发射/任务响应背压、异线程响应过滤和退出前 store 排空。

修复前，当前工作树的三个越界场景均复现 `task executed 3/4 instructions`。
报告固定版本 `bf7a4c50a5b6fc2171c8119e5f750def4acf82e3` 的计数路径与修复前一致；
这里运行的是当前工作树的 Parallel ChiselSim/Verilator 回归，不是该版本的 VCS
CFG-MAIN 双组整机重放。直接断言的计数位于 TaskResp，未单独探测 Top 内部的
Fork 输入响应；其连接通过仲裁器透传同一个 `VecVForkTaskResp`。

```bash
RVTNG_CHISELSIM_JOBS=8 ./mill --no-server test.testOnly rvtng.flexvec.VecGroupSpec -- -z 'count dynamic branches'
RVTNG_CHISELSIM_JOBS=8 ./mill --no-server test.testOnly rvtng.flexvec.VecGroupThreadControllerSpec -- -z 'scalar exit branches'
```

## 新增测试

1. 选择上述四类中的一个文件；新增激活函数应加入 `FlexVecActivationSpec.scala`，不要新建 support 文件。
2. 用 `ClockHandsBuilder` 构造 kernel，常数优先用 `g2vBroadcast32` 或 `g2sBroadcast64`。
3. 固定简单循环用 `builder.loop`；需要数据相关控制流时才用 `dynamicLoop`。
4. 用 `UramModel`/`SparseMemModel` 初始化输入，并通过 `Task` 描述 iterator。
5. 调用 `runWorkload`，检查数值、精确内存请求数、`kernel.length` 和必要的吞吐门槛。
6. 指令新增时，同时补充 `FlexVecInstructionThroughputSpec` 的类别覆盖和对应模块级语义测试。

## 运行方式

编译：

```bash
./mill --no-server test.compile
```

串行运行四个高层测试：

```bash
make test-flexvec
```

四个 suite 分别放入独立 JVM 并行运行：

```bash
make test-flexvec-parallel
```

四个 suite 的公共 VecGroup 使用同一个内容寻址 Verilator 构建；各 suite
内部互不依赖的复位场景通过 `compileCached` / `runParallel` 启动独立仿真
进程。XS-SRAM/MBIST 注册表相关的 elaboration 仍由 `ParallelChiselSim`
串行保护。可用 `RVTNG_CHISELSIM_JOBS` 控制构建和仿真的最大并发数。
每个 fork 默认给 Verilator 4 个编译 job，可通过
`make test-flexvec-parallel FLEXVEC_SIM_JOBS=2` 调低资源占用。

只做基础吞吐/结构化循环 smoke test：

```bash
make test-flexvec-quick
```

也可以单独运行任一类别：

```bash
./mill --no-server test.testOnly rvtng.flexvec.FlexVecActivationSpec
```
