# FlexVec Attention 算子实现说明

## 实现范围

当前 ChiselSim workload 实现 FlashAttention 中 QK 与 PV 之间的 online-softmax 核心。输入是已经完成缩放、按 FP32 保存的 score tile，以及上一轮的 `M/L` 状态；输出是原地写回的概率 `P` 和更新后的 `M/L`：

```text
tileMax[r] = max(score[r, 0:D])
newM[r]    = max(oldM[r], tileMax[r])
P[r, c]    = exp2(score[r, c] - newM[r])
tileSum[r] = sum(P[r, 0:D])
alpha[r]   = exp2(oldM[r] - newM[r])
newL[r]    = alpha[r] * oldL[r] + tileSum[r]
```

一个 thread 固定处理 8 行，`D` 支持 128 和 256。当前 workload 假定全部 `D` 个元素有效，不包含 causal/ragged mask，也不包含 QK、PV 矩阵乘法和最终的 O normalization。score 必须在进入 workload 前转换到 `exp2` 所需的缩放域。

## 数据布局与 stride u2v

score 按 8 个连续 row-major 行保存。每行占 `D * 4B`，每个 slice 是 8 个 FP32，也就是 32B：

```text
score[r, c] address = taskBase + r * D * 4 + c * 4
slice s base        = taskBase + s * 32
lane                = r * 8 + (c mod 8)
```

score load/store 使用 iterator selector 0，并把 `uramChannelStride` 配成一整行的字节数 `D * 4`。一次 64-lane u2v 被 VecLSU 分成两个 128B beat，每个 beat 又包含四个 32B channel：

```text
beat 0: channel 0..3 -> row 0..3 的同一个 8-element slice
beat 1: channel 0..3 -> row 4..7 的同一个 8-element slice
```

因此一条带 stride 的 u2v 可以同时取得 8 行各 8 个元素，并在 VecRF 中形成 8 个互不混合的 8-lane group。概率 P 使用相同的 stride 布局写回原 score 地址。

`M/L` 使用 iterator selector 1 和默认 32B channel stride。每个 row 的标量状态在对应的 8-lane group 内复制，整个 8-row 状态正好占一个 64-lane FP32 向量：

| 项目 | D=128 | D=256 |
| --- | ---: | ---: |
| `rowBytes` | 512B | 1024B |
| score tile | 4096B | 8192B |
| `M` offset | 4096B | 8192B |
| `L` offset | 4352B | 8448B |
| task stride | 8192B | 16384B |

## 指令调度

### 1. 最大值扫描

先按 32B 步长扫描一行的全部 slice。每次 stride u2v 取得 8 行各 8 个 score，随后用新的 FP32 `max` 指令做逐 lane 累积。此阶段不做横向规约，因此长向扫描期间只有一个短依赖链。

8 行各自读完全部 `D` 个元素后，才依次执行 `shuffle_xor 4`、`shuffle_xor 2`、`shuffle_xor 1`，每级后接一次 FP32 `max`。三级规约只在各自的 8-lane group 内传播，最终每个 lane 都持有所属行的 `tileMax`。

### 2. 概率与求和扫描

读入 `oldM`，通过 FP32 `max` 得到 `newM`。随后第二次按 32B slice 扫描 score，逐 slice 执行：

```text
load score -> score - newM -> exp2 -> store P -> accumulate tileSum
```

和最大值阶段相同，扫描期间只做逐 lane 的 `tileSum` 累积；所有 `D` 个元素读完后，再执行 `xor 4/2/1` 三级 shuffle + FP32 add，得到每行完整的 `tileSum`。

### 3. Online 状态更新

最后在 VecRF 中计算 `alpha` 和 `newL`，并只提交最终的 `M/L`。P 已在第二遍扫描中原地写回，供后续 PV 矩阵乘法使用。

## Clock-Hands 与 URAM 访问

指令生成器在 Scala 构造期同步模拟两组 16-entry Clock-Hands。每次编码 `vrs` 时都会计算源值相对当前 hand 的年龄，并用 `require(age < 16)` 拒绝越界程序。D=128 和 D=256 使用同一寄存器调度，最大源年龄均为 4。

queue 0 保存 score、概率、扫描累积值等短生命周期数据；queue 1 保存 shuffle 结果和跨阶段状态。`max(rowMax, oldM)` 直接把 `newM` 写入 queue 1，不需要自拷贝。`tileSum` 通过逐 slice 自更新保持在最新 Clock-Hand，`alpha` 生成后立即消费。

实现不对 `newM`、`tileSum` 或 `alpha` 做 spill/reload。URAM 访问只有两遍 score 读取、P 原地写回、M/L 初始读取和最终提交。下表中的请求数按 VecLSU 的 128B beat 计数，每个 beat 在顶层拆成四个 32B channel 访问：

| D | Slices | 指令数 | Read beats/task | Write beats/task | 最大 Clock-Hand 年龄 |
| ---: | ---: | ---: | ---: | ---: | ---: |
| 128 | 16 | 131 | 68 | 36 | 4 |
| 256 | 32 | 243 | 132 | 68 | 4 |

其中指令数为 `7 * slices + 19`，read beats 为 `4 * slices + 4`，write beats 为 `2 * slices + 4`。D=128 的 131 条指令包括 34 条 load、18 条 store 和 79 条计算/Shuffle 指令；D=256 的 243 条指令包括 66 条 load、34 条 store 和 143 条计算/Shuffle 指令。正确性测试会精确检查请求数，任何额外 spill 都会直接导致失败。

## LSU 与 RF 读取流水

VecLSU 使用 8-entry ordered outstanding FIFO 跟踪 URAM 命令。一个命令的 request 发完后即可开始下一个命令，不等待前一个 response。URAM response 必须与 request 同序返回，因此 URAM request 的 `id` 恒为 0，response 也不再通过 ID 查找上下文。SparseMem 仍经过共享 route queue，继续使用原有 ID。

store 和普通 Shuffle 还需要先从四个 SubCore 读取 VecRF。VecGroup 为这类读取增加了独立的 8-entry ordered FIFO：

1. 调度器发射指令时，把 LSU/Shuffle 归属和写回元数据压入 FIFO。
2. 同拍向四个 SubCore 发 RF read，并预留未来的 LSU command credit 或 Shuffle metadata slot。
3. RF response 按请求顺序返回，FIFO 头决定数据送往 LSU 还是 Shuffle。
4. 等待 RF response 的四个周期内，Group 可以继续选择其他 thread 发射。

这条路径不携带额外 ID。带动态 Shuffle amount 或 scalar metadata 的 LSU 仍走原串行状态机；它们不在当前 Attention 指令流中。

## RF 写回预约

Shuffle 的结果延迟固定。调度器只在指令 `fire` 时把目标 bank 和写回周期写入 RF reservation table，因此一条 Shuffle 只占一个 slot，不需要等结果返回后再次仲裁。

LSU load 的返回时间不固定，但数据到达 LSU 后，RF 写回时间可以确定。此时调度器执行一次预约：

1. 从 reservation table 中选择目标 bank 最早可用的 slot。
2. 将该 slot 写入 reservation table；pending valid 后续继续保持时不会重复预约。
3. 同拍把 `threadId`、`variableId` 和剩余周期通知源 ThreadController。
4. ThreadController 将对应依赖从 variable-latency 改成固定倒计时。倒计时到 0 后，下一条依赖指令可以继续发射。
5. 预约周期到达时，四个 SubCore 的 LSU block-write 同拍完成；硬件断言禁止提前写回或错过预约 slot。

预约通知不会在数据写入前直接清除依赖。它只是把未知完成时间转换成已知倒计时。通知后 variable ID 可以复用，因此真实 load completion 不再进入原来的 variable-ID 完成路径；store completion 仍保留，用来维护 pending-store 计数。

该机制只保护实际写回的一个 bank、一个周期。它不使用全局 `lsuRfWritePending` 门控，也不会在 LSU pending 的整个期间屏蔽同 bank 指令。

## 调度性能事件

每个 VecGroup 每周期只产生一个调度事件。事件通过 `RVTPerfPlacer` 接入 PMU，字段名为 `vecGroup0<Suffix>` 和 `vecGroup1<Suffix>`：

| Suffix | 含义 |
| --- | --- |
| `Issue` | 一条 vector 指令被 Group 接收 |
| `Idle` | Group 内没有 active thread |
| `FetchWait` | active thread 正在请求或等待指令 |
| `SourceDependency` | Clock-Hands 源操作数尚未完成 |
| `DestinationQueue` | 目标 Clock-Hand 队列尾项尚未释放 |
| `VariableId` | variable-latency write ID 已占满 |
| `RfWait` | RF 读写 reservation 冲突或 SubCore 入口阻塞 |
| `AluConflict` | 对应 ALU group 的 initiation interval 尚未结束 |
| `LsuCredit` | 没有未预留的 LSU command credit |
| `LsuData` | 串行 LSU 路径等待 RF data |
| `ShuffleData` | 串行 Shuffle 路径等待 RF data 或 metadata slot |
| `Scalar` | 等待 scalar metadata、scalar pipeline 或 compare 写回 |
| `Writeback` | LSU block-write 占用 RF，或 task 正在排空写回 |
| `Other` | decode/状态切换等未归入上述项目的周期 |

硬件对这组信号做 one-hot 断言。测试也按同一组事件统计，不使用波形后的软件推断。

这 14 个主事件的统计单位是 Group-cycle，不是 Thread-cycle。一个 Group 每拍最多发射一条指令：只要 8 个 Thread 中有一个实际发射，该拍就只计 `Issue`；只有整个 Group 没有发射时，才按调度优先级选一个主暂停原因。因此主事件的总和恰好等于窗口周期数，`Issue / window cycles` 就是该 Group 的 IPC。

`AluConflict` 另有 6 个诊断事件：`MuxMinMax`、`FpAddSub`、`Multiply`、`Integer`、`Sfu` 和 `Convert`。调度器会检查全部 8 个 Thread，对每类 ALU 做 OR；这些明细仅在主原因为 `AluConflict` 的周期计数，但不是 one-hot。例如同一拍 Thread 0 等待 FP Add/Sub、Thread 3 等待 SFU，则总 `AluConflict` 增加 1，`FpAddSub` 和 `Sfu` 也各增加 1。所以 6 个明细事件的和可以大于总 `AluConflict`；它们表示“该类冲突在本拍是否存在”，不表示被阻塞的 Thread 数。

CLI 的每个性能窗口分别显示 `Vec G0 IPC` 和 `Vec G1 IPC`，并紧凑列出 RF 暂停比例、总 ALU 暂停比例、占比最高的 ALU 明细以及源依赖比例。

## 性能

吞吐测试使用一个 VecGroup、8 个并行 thread、32 个 task，共处理 256 行；URAM 和取指响应延迟均固定为一拍。吞吐按实际参与计算的 score 标量计数，每个 `(row, column)` 对应 1 score：

| 实现 | D | 指令/task | Cycles | IPC/Group | Scores/(Cycle*Group) |
| --- | ---: | ---: | ---: | ---: | ---: |
| eight-row，串行 LSU/RF | 128 | 132 | 11,792 | 0.358 | 2.779 |
| eight-row，URAM outstanding、RF 取数仍串行 | 128 | 131 | 8,597 | 0.488 | 3.812 |
| eight-row，URAM + RF 全流水、全局写回阻塞 | 128 | 131 | 6,853 | 0.612 | 4.782 |
| eight-row，同 bank 写回屏蔽 | 128 | 131 | 6,439 | 0.651 | 5.089 |
| eight-row，RF 写回预约表 | 128 | 131 | 6,127 | 0.684 | 5.348 |
| eight-row，串行 LSU/RF | 256 | 244 | 22,219 | 0.351 | 2.950 |
| eight-row，URAM + RF 全流水、全局写回阻塞 | 256 | 243 | 12,787 | 0.608 | 5.125 |
| eight-row，同 bank 写回屏蔽 | 256 | 243 | 12,032 | 0.646 | 5.447 |
| eight-row，RF 写回预约表 | 256 | 243 | 11,512 | 0.675 | 5.693 |

相对最初的 eight-row 实现，最终 D=128/256 的周期数分别减少 48.0% 和 48.2%，score 吞吐分别提高 92.5% 和 93.0%。与同 bank 写回屏蔽相比，预约表又将周期数降低 4.8% 和 4.3%。旧 one-row Attention 测试已经删除，只保留 eight-row D=128/256 回归；门槛为 `IPC/Group >= 0.65` 且 `Scores/(Cycle*Group) >= 2.7`。

最终调度事件分布如下。表中比例以单 Group 总周期为分母，“其他”合并了未单列的事件：

| D | Issue | Writeback | RfWait | AluConflict | SourceDependency | 其他 |
| ---: | ---: | ---: | ---: | ---: | ---: | ---: |
| 128 | 4,192 / 68.4% | 191 / 3.1% | 932 / 15.2% | 663 / 10.8% | 64 / 1.0% | 85 / 1.4% |
| 256 | 7,776 / 67.5% | 161 / 1.4% | 1,893 / 16.4% | 1,523 / 13.2% | 93 / 0.8% | 66 / 0.6% |

ALU 冲突明细如下，“重叠”表示同拍既有 Thread 等待 FP Add/Sub，又有 Thread 等待 SFU：

| D | 总 AluConflict | FP Add/Sub | SFU | 重叠 |
| ---: | ---: | ---: | ---: | ---: |
| 128 | 663 | 26 | 655 | 18 |
| 256 | 1,523 | 33 | 1,506 | 16 |

其他四类 ALU 在这两个 workload 中均为 0。`LsuData` 已从 D=128 优化前的 1,905 cycles（22.2%）降为 0。D=128/256 的 `Writeback` 只占 3.1%/1.4%，不再是主要停顿。当前较大的两项是 `RfWait` 和 `AluConflict`；后者几乎全部来自 SFU 的 `sfuRatio=8`，而不是 FP add/multiply 或 max/min。

默认顶层有两个 VecGroup，因此合计实测速率估算为 D=128 的 10.696 scores/cycle 和 D=256 的 11.386 scores/cycle。单 Group 回归同时直接汇报 `Scores/(Cycle*Group)`。NeoMat 的核心峰值是每拍生成 `16 * 8` 个 D=16 partial score；计入 FlashAttention 的 QK 和 PV 两次矩阵乘法后，对应的完整 score 速率是：

```text
matrix score rate = 16 * 8 / (2 * D / 16)
```

| D | 双 VecGroup Attention | QK+PV BF16 矩阵段 | 覆盖率 |
| ---: | ---: | ---: | ---: |
| 128 | 10.696 scores/cycle | 8 scores/cycle | 133.7% |
| 256 | 11.386 scores/cycle | 4 scores/cycle | 284.6% |

D=128 和 D=256 均能跟上对应 QK+PV BF16 矩阵段。这里的双 Group 数字按两个独立 VecGroup 的单 Group 实测速率相加；两个 Group 有各自的 LSU 与 URAM 接口。

## 验证入口

测试按职责分成两层，不重复执行相同的结果检查：

- `FlashAttentionVecFlowSpec` 对 D=128/256 各运行一个 eight-row task，验证 P、M、L 数值、Clock-Hands 范围和精确 URAM 请求数；无 spill 约束只在这里检查。
- `VecGroupOperatorThroughputSpec` 对 D=128/256 各运行 32 个 eight-row task，只检查 PMU issue 计数、IPC 和元素吞吐，不再逐 task 回读 P/M/L，也不重复检查 URAM 请求数。
- `FlashAttentionEightRowTestSupport` 只提供两层测试共享的指令流、地址布局、初始化数据和参考模型，本身不包含测试用例。

验证命令如下：

```bash
./mill --no-server test.testOnly rvtng.flexvec.FlashAttentionVecFlowSpec
./mill --no-server test.testOnly rvtng.flexvec.VecGroupOperatorThroughputSpec -- \
  -z 'sustain eight-row D=128/256 attention throughput'
```
