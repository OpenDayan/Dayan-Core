# SparseMem 测试与时序说明

本文说明 FlexVec SparseMem 的接口、请求合并规则、Bank 时序，以及当前测试实际覆盖的行为。对应的主要测试文件是：

- `src/test/scala/rvtng/flexvec/VecSparseMemSpec.scala`
- `src/test/scala/rvtng/uram/SparseMemSyncBarSpec.scala`
- `src/test/scala/rvtng/uram/SparseMemRequestQueueSpec.scala`
- `src/test/scala/rvtng/flexvec/VecLSUSpec.scala`
- `src/test/scala/rvtng/flexvec/VecGroupDecoderSpec.scala`
- `src/test/scala/rvtng/flexvec/VecGroupThreadControllerSpec.scala`
- `src/test/scala/rvtng/flexvec/FlexVecTopSpec.scala`
- `src/test/scala/rvtng/flexvec/FlexVecInstructionThroughputSpec.scala`
- `src/test/scala/rvtng/flexvec/FlexVecRadixSortSpec.scala`

2026-09-10 的调度组合路径调整及前后吞吐对比见
[SparseMem 时序优化记录](SparseMem时序优化-20260910.md)。

## 配置与接口宽度

默认 FlexVec 配置为 64 lane，但 SparseMem 接口只传输半个向量：

```text
Vec laneWidth          = 64
SparseMem lane width   = laneWidth / 2 = 32
SparseMem beat count   = 2
SRAM bank count        = 32
entries per bank       = 64
word width             = 32 bit
LSU outstanding depth = 8
Sparse context depth   = 4
```

因此，一条 64-lane sparse 指令由 LSU 拆成两个有序的 32-lane beat。每个 SparseMem 请求包含 32 个 `offset`、32-bit `mask` 和 32 个 32-bit `inData`；响应也返回 32 个 32-bit `outData`。

SRAM 的物理组织保持为 32 个独立的单端口 Bank，每个 Bank 有 64 个 32-bit word，总容量为：

```text
32 * 64 = 2048 words = 8192 bytes
```

地址按 word 编址。低 5 bit 选择 Bank，再高 6 bit 选择 Bank 内 row；更高地址位按 SRAM 容量自然别名。

## Sparse atomic 指令语义

Sparse atomic 指令只更新 SparseMem，不产生向量寄存器结果。indexed 和 dynamic 两类 atomic add/and/or/xor 都采用同一语义：

- `vrs1` 提供每个 lane 的 operand；
- `vrs2` 提供每个 lane 的 byte offset；
- scalar mask 选择 active lane；
- indexed 形式从指令附带的 64-bit data 取得 base address；
- dynamic 形式从 scalar register 取得 base address；
- 指令不分配 Clock-Hands 目的寄存器，也不占用 variable write ID 或 VecRF 写回端口；
- 两个 32-lane beat 全部完成后，LSU 产生 store 类 completion，ThreadController 用 pending-store 计数保证 task 不会提前结束。

编码中的 `vb` 对 atomic 不再表示目的 Hands，因为 atomic 没有向量目的操作数。软件应将该位写为 0。原来把 SparseMem old data 重组后写回 VecRF 的行为已经删除；需要读取更新后的值时，应显式发出 sparse load。

SparseMem 内部接口仍返回每个 beat 的完成响应。Bank response 中保留 old data，供 Bank 级时序验证和内部 RAW 顺序检查使用，但 LSU 对 atomic 丢弃该数据，只消费 response ID 和完成握手。

## 每个 Bank 的调度方式

每个 Bank 都由独立的 `SparseMemBank` 模块管理。顶层先按 Bank 划分 active lane，再由每个 Bank 从尚未发出的 lane 中选择编号最低的一项。不同 Bank 可以并行前进，同一 Bank 内的冲突则按低 lane 优先顺序处理。

未置位的 lane 不访问 SRAM，其 `outData` 保留请求中的 `inData`。

### Load

Load 会合并同一 Bank、同一 row，也就是同一物理地址的所有待处理 lane。Bank 只读一次 SRAM，然后把同一个 old data 返回给组内所有 lane。

同一 Bank 但 row 不同的 load 不会合并，仍按低 lane 优先顺序分次访问。

### Atomic add：只合并 0/1 operand

当当前最低 lane 的 add operand 是 0 或 1 时，Bank 会合并同一地址上所有 operand 为 0 或 1 的 add：

```text
实际写回增量 = PopCount(组内 operand == 1)
```

operand 为 0 的 lane 也属于该组，但对写回增量贡献 0。Bank 内部 response 会携带这次 atomic 的 old data，架构层不会把它写回 VecRF。这样只需要对单 bit 做 PopCount，不再构造 32-bit 加法规约树。

同一地址上的非二值 add 不加入该组。例如初值为 10，四个 lane 的 operand 依次为 `0, 1, 2, 1`：

```text
0/1 组先执行，PopCount = 2，Bank 内部 old data 为 10，SRAM 更新为 12
operand 2 随后单独执行，Bank 内部 old data 为 12，SRAM 最终更新为 14
```

### Store、非二值 add、and/or/xor

以下操作不做同址合并，每次只消费当前编号最低的 lane：

- store
- operand 不是 0/1 的 add
- and
- or
- xor

所以，同址 store 会按 lane 编号从低到高依次写入，最高编号的冲突 lane 是最终写入者。同址 atomic 则会依次看到前一项的写回结果，而不是全部返回同一个初始值。

## Bank 精确时序

以下时序以一个已经规约好的 Bank 请求在 `SparseMemBank.io.req` 握手的周期为 C0。Bank 输入不是 flow-through，SRAM 输出到 Bank 响应之间也有明确的寄存边界。

| 周期 | Load | Atomic | Store |
| --- | --- | --- | --- |
| C0 | 请求写入 Bank 输入寄存器；不访问 SRAM | 请求写入 Bank 输入寄存器；不访问 SRAM | 请求写入 Bank 输入寄存器；不访问 SRAM |
| C1 | 发出 SRAM read | 发出 SRAM read；可同时把后一请求缓存在输入寄存器 | 发出 SRAM write |
| C2 | SRAM 给出 raw read data，写入响应队列 | SRAM 给出 old data；同周期计算并占用端口写回，后一请求被阻塞 | 完成信息写入响应队列 |
| C3 | 寄存后的 Bank response 可见 | 寄存后的 old-data response 可见；缓冲的后一请求此时才能访问 SRAM | 寄存后的完成 response 可见 |

Atomic 的 C1 和 C2 连续占用同一个单端口 SRAM：C1 读旧值，C2 写新值。C2 强制拉低 Bank 的请求 ready，也不会发出缓冲请求，从而排除同 Bank 的 RAW 冲突。计算使用 SRAM old data 和此前已寄存的 operand；对于合并的二值 add，该 operand 已经是 PopCount 结果。

普通 load 和 store 不需要 atomic 写回周期。在响应队列有 credit 时，Bank 的弹性输入寄存器允许它们保持一拍一项的 SRAM 访问吞吐。

顶层 SparseMem 收集各 Bank response 中的 `laneMask`，更新对应 context 的 `outData`。只有当前最早 context 的所有 active lane 都完成后，顶层才拉高整笔 32-lane 响应的 `valid`。若下游施加 backpressure，该响应和数据保持不变；只要 4-entry context ring 尚有空位，前端仍可继续接收请求。

## SparseMem 有序流水

SparseMem 使用 4-entry context ring，以 `allocatePtr`、`dispatchPtr` 和 `collectPtr` 分离请求接收、Bank 发射和响应收集。前一个 context 的 Bank 请求全部发出后，即可发射下一个 context，不需等待前者返回。

每个 Bank 的 2-entry response queue 保持该 Bank 的请求顺序。顶层只对 `context == collectPtr` 的 Bank response 拉高 `ready`；后续 context 的响应留在各 Bank 的原有队列中，不进入额外的 ROB 或弹性 FIFO。因为 Bank 请求本身也按 context 顺序发射，队列头不会被后续 context 阻塞；SparseMem 的外部响应严格按 `req.fire` 顺序返回。

2-entry Bank response queue 是普通 load/store 保持每拍一项 SRAM 访问的最小深度；收缩为 1 entry 会在 SRAM response 的寄存边界引入隔拍气泡。

4 个 context 不用于响应重排，而是用来覆盖 Bank atomic 读、写回和顶层有序收集之间的流水距离。`SparseMemSpec` 使用 RadixSort 首轮 65,536 个 FP32 输入生成 2,048 笔 32-lane histogram atomic 请求，实测如下：

| 实现 / Context depth | Cycles | Requests/cycle | Request stalls | 相对旧 FSM 周期 |
| --- | ---: | ---: | ---: | ---: |
| 旧单 context FSM | 12,288 | 0.166667 | 10,235 | 基线 |
| 2 | 6,101 | 0.335683 | 4,047 | -50.4% |
| 4 | 4,099 | 0.499634 | 2,043 | -66.6% |
| 8 | 4,099 | 0.499634 | 2,035 | -66.6% |

Depth 4 相比旧 FSM 减少 66.6% 周期，请求吞吐提高到 3.00 倍；相比 depth 2 减少 32.8% 周期，并已达到单 Bank atomic 每两拍接收一笔的结构上限。Depth 8 不再减少周期，因此默认保留 4。测试同时逐笔检查 atomic old-data response 的顺序，并回读 64 个 bucket 验证最终计数。

VecLSU 的 context depth 是另一个独立参数。在修改前 `HEAD f9984d1` 和当前实现上运行同一个 65,536 输入、FP32 Top-1024 端到端回归，结果如下：

| 阶段 | 旧 FSM cycles | 当前 cycles | 周期变化 |
| --- | ---: | ---: | ---: |
| Histogram 0 | 7,508 | 4,196 | -44.1% |
| Prefix 0 | 197 | 202 | +2.5% |
| Histogram 1 | 7,916 | 6,625 | -16.3% |
| Prefix 1 | 197 | 202 | +2.5% |
| Histogram 2 | 6,614 | 6,625 | +0.2% |
| Prefix 2 | 197 | 202 | +2.5% |
| Select | 4,275 | 4,208 | -1.6% |
| **Total** | **26,904** | **22,260** | **-17.3%** |

端到端 IPC 从 0.626152 提高到 0.756783，提高 20.9%。第 0 轮 Histogram 的 `LsuCredit` 暂停从 4,012 cycles 降到 58 cycles，是主要收益来源。第 1 轮修改前只发出 1,668 笔 active Sparse beat，当前固定发出 2,048 笔，仍减少 16.3% 周期；第 2 轮修改前只有 33 笔 active beat，固定空 beat 的开销使两者基本持平。

完整 Top-K RadixSort 在当前 LSU depth 4 时为 23,311 cycles，depth 8 时为 22,260 cycles，后者减少 4.5% 周期，因此 LSU 恢复为 8-entry。该端到端测试中 SparseMem 使用行为模型，用于比较 VecGroup/LSU 路径，不用它判断 SparseMem RTL 的 context depth；前一张表才是真实 SparseMem RTL 的对比。

## `SparseMemSpec` 的参考模型

测试中的软件模型复现了硬件的 per-Bank、低 lane 优先调度：

1. 先按地址低 5 bit 将 active lane 分到 32 个 Bank。
2. 每个 Bank 从编号最低的 pending lane 开始。
3. Load 取出该地址的全部 pending lane。
4. 二值 add 取出该地址上全部 0/1 operand，并以 1 的数量作为 operand。
5. 其他操作只取当前 lane。
6. 更新模型内存和 atomic old-data 响应，再继续处理剩余 lane。

由于不同 Bank 不会访问同一个物理 word，各 Bank 的模型可以独立推进。

## `SparseMemSpec` 定向覆盖

当前定向测试覆盖以下行为。

### 32-lane 接口和同址 load

测试显式检查 `params.sparseLaneWidth == 32`。多个 lane load 同一地址时，它们收到同一个 old data；未置 mask 的 lane 保留原始 `inData`。

### Store 不合并

lane 2、5、9 向同一地址分别写入 222、555、999。测试期望三次写入按低 lane 顺序发生，后续 load 读到 999。

### 二值 add 合并和非二值 add 串行

测试使用 operand `0, 1, 2, 1` 和初值 10，检查：

- 三个二值 lane 均返回 10；
- operand 2 的 lane 返回二值组写回后的 12；
- SRAM 最终值为 14。

这同时覆盖了 add 0 lane“Bank 内部 old data 正确、PopCount 贡献为 0”的语义。该 old data 不属于 atomic 指令的架构结果。

测试还连续发送两个 32-lane 同地址 `add 1` 请求：初值为 20 时，第一拍所有 lane 返回 20 并写回 52，第二拍所有 lane 返回 52 并写回 84。这覆盖了 LSU 常见的两个半向量 beat 间 RAW 及 32-bit PopCount 路径。

### and/or/xor 不合并

每项用两个 lane 访问同一地址。测试检查第二个 lane 返回第一个 lane 写回后的值，并通过后续 load 验证最终 SRAM 内容。

### 空 mask 和响应 backpressure

`mask == 0` 时不访问 SRAM，整个响应保持输入数据。

另一个用例将 `resp.ready` 拉低三拍，逐拍检查：

- `resp.valid` 持续为高；
- `resp.bits.outData` 逐 bit 保持不变；
- context ring 未满时 `req.ready` 保持为高，响应 backpressure 不会立即阻塞请求端。

另外连续接收 4 个请求，其中包含同地址 store/load 和空 mask load，在响应端 backpressure 下填满 context ring。恢复 `resp.ready` 后，测试检查 4 个响应严格按请求接收顺序返回。

### 随机模型对比

随机测试先初始化地址区间 `[256, 320)`，避免依赖 SRAM 上电值，然后执行 80 条随机指令。随机内容包括：

- load、store、add、and、or、xor；
- 1 到 16 个 active lane；
- base address 0、64 或 128；
- 多 lane 命中同一 hot address；
- 同 Bank 不同 row 的冲突；
- add 中较高比例的 0/1 operand，以及非二值 operand。

每条指令都会比较所有 32 个输出 lane。软件模型同步更新内存状态，后续访问同一地址时会继续核对 SRAM 的写回结果。

## `SparseMemBank` 时序覆盖

ChiselSim 不能直接 peek Bank 内部的 SRAM 端口，因此 Bank 级测试通过外部 `req.ready`、`resp.valid`、response data 和逐拍空窗来检查上述时序：

1. Store 请求进入后不会立即产生完成响应，用它预置测试 row 为 10。
2. C0 接受 atomic，此时没有响应。
3. C1 仍无响应，并能把后一笔同址 load 缓存在弹性输入寄存器。
4. C2 是 atomic writeback 阻塞周期：`req.ready` 必须为低，第三笔请求不能覆盖已缓存的 load，Bank response 也尚未出现。
5. C3 才出现寄存后的 atomic old-data response，返回 10；`req.ready` 同时恢复，缓存的 load 开始向前推进。
6. C4 没有 load response，说明 SRAM 返回值没有直接穿透到 Bank 输出。
7. C5 出现 load response 且数据为 11，证明它读到了 atomic 写回结果，也证明 Bank 输出有一拍寄存延迟。
8. 将 `resp.ready` 拉低后连续发送 store，填满两项响应队列；第三项可以留在弹性输入寄存器，但不能在没有 response credit 时继续向 SRAM 发射。
9. 恢复 `resp.ready` 时，同拍 dequeue 返还的 credit 能让已缓冲请求发射，并让外部保持的下一请求替换输入寄存器；四个 response 的 lane mask 顺序保持不变。

RTL 内的断言另外约束 atomic writeback 必须占用读请求后的周期，且该周期不能接收或发出另一笔 Bank 请求。

## LSU 宽度与 32B URAM Channel

`lsuPortBytes` 和 URAM Channel 宽度相互解耦。URAM 访问粒度固定为一个 32B word，LSU 宽度可配置为 32B、64B 或 128B，分别对应 1、2 或 4 个并行 32B 子通道。这些子通道在 `URAMIf` 中表示为多个 port，共享原有的一组 Decoupled 握手，不增加请求/响应汇合层。默认 128B LSU 中，64-lane 向量仍分成两个 LSU beat，每个 beat 原子拆分到四个 port：

```text
LSU beat 0: lane  0 .. 31
  channel 0: lane  0 ..  7, address = base
  channel 1: lane  8 .. 15, address = base + 32
  channel 2: lane 16 .. 23, address = base + 64
  channel 3: lane 24 .. 31, address = base + 96

LSU beat 1: lane 32 .. 63, channel address = base + 128 + channel * 32
```

`VecLSUSpec` 检查 LSU beat 的 request ID、地址、mask、数据切片和有序响应重组。`FlexVecTopSpec` 则检查每个 LSU beat 的四个 32B port 在同一次握手中发出，其地址和数据切片相互独立。这使每个 32B 地址都能独立参与 Swizzle 地址变换，同时保留宽 LSU 的并行带宽。

SparseMem 同样使用两个 32-lane beat。LSU 可在任一 response 返回前连续发出两个 beat：

```text
发送 sparse beat 0 -> 发送 sparse beat 1
接收 sparse beat 0 response -> 接收 sparse beat 1 response
```

两个 beat 的 ID 低位分别为 0 和 1。测试检查每个 beat 的 mask、`inData` 和 `offset` 切片；sparse store 和 sparse atomic 都在两笔有序响应完成后产生 store 类 completion，且不写 RF。只有 sparse load 会收齐两个 response data，并重组为 64-lane 向量写回 RF。一个 URAM 命令后面的 SparseMem 响应即使提前到达，也会留在 SparseMem 端口，等待 URAM 响应按全局命令顺序先完成。

LSU 不再检查 sparse beat 的 mask 是否为空；每条 sparse 指令固定发出两个 beat。`mask=0` 的请求由 SparseMem 分配一个 context 并返回有序空响应，因此 LSU 中没有空请求 bypass 或特殊 completion 路径。

`FlexVecTopSpec` 还通过完整顶层路径检查了默认 128B LSU 的两 beat load/store，以及每个 beat 内四个 32B Channel 的地址递增规则。

## 128B LSU 算子性能

`FlexVecInstructionThroughputSpec`、`FlexVecActivationSpec` 和
`FlexVecAttentionSpec` 固定使用默认 128B LSU，每个 LSU beat 并行访问 4 个
32B URAM Channel。SiLU 常数通过指令 broadcast 进入 VecRF，不占用 URAM 读取。
Attention 使用 eight-row workload，D 支持 128/256，最低吞吐要求为
2.7 Scores/(Cycle*Group)。

Attention 的数据布局、stride u2v 地址映射、三级规约、Clock-Hands 规划、精确 URAM 请求数和新旧性能对比见 [Attention算子实现说明](Attention算子实现说明.md)。

Add、sub、mul 分别独立运行 32 task × 120 条向量指令 × 64 lane，即每个算子
245,760 次标量 FP32 运算。循环体通过 FlexVec 结构化 loop 重复，静态 kernel
只保留 6 到 9 条指令：

| 算子 | Cycles | 实测 FP ops/cycle | 单 VecGroup 结构峰值 | 利用率 |
| --- | ---: | ---: | ---: | ---: |
| add | 7,871 | 31.223 | 32.0 | 97.57% |
| sub | 7,871 | 31.223 | 32.0 | 97.57% |
| mul | 7,975 | 30.816 | 32.0 | 96.30% |

这三个 workload 的算术段不再访问 URAM：源操作数从 VecRF 读取，结果写回 VecRF，只有 task 边界的 load/store 计入总周期。Add/sub 使用 queue 1 中分布在四个 Bank 的只读常量，结果写 queue 0，不存在算术 RAW 依赖；mul 使用驻留在 queue 0 的 `1.0 × 1.0` 链，由 8 个 thread 隐藏固定结果延迟。`fpAddSubRatio=2` 和 `multiplyRatio=2`，因此单 `VecGroup` 中每类资源的结构上限均为 64 lane / 2 = 32 FP ops/cycle。

混合基准在每个 task 中交错执行 60 条 FP add 和 60 条 Int add，每类共
122,880 次标量运算。静态 kernel 为 11 条指令。测试先在 VecRF queue 1 的
四个 Bank 各驻留一份只读常量，算术结果写 queue 0，并在结构化循环体内轮换
源 Bank 消除 RAW 依赖。FP add 和 Int add 使用独立 ALU group，但共享单发射端口，
所以结构理想值是 32 FP + 32 Int = 64 ops/cycle：

| Workload | Cycles | FP add ops/cycle | Int add ops/cycle | Combined | 结构理想值 | 利用率 |
| --- | ---: | ---: | ---: | ---: | ---: | ---: |
| FP add + Int add | 4,794 | 25.632 | 25.632 | 51.264 | 64.0 | 80.10% |

混合实测尚未接近 32+32，差距不来自 LSU 或算术 RAW 依赖，可作为后续分析共享 issue、VecRF Bank reservation 和 thread fetch 调度的回归基线。

上表测量的是单个 `VecGroup`。默认顶层有两个 `VecGroup`，对应理论合计峰值为 64 FP ops/cycle，但不对单组实测结果乘二。

这些数字用于 RTL 相对性能回归，不代表带完整 URAM 争用和后端延迟的系统级周期。

## 运行测试

```bash
./mill --no-server test.testOnly rvtng.flexvec.SparseMemSpec
./mill --no-server test.testOnly rvtng.flexvec.VecLSUSpec
./mill --no-server test.testOnly rvtng.flexvec.VecGroupDecoderSpec
./mill --no-server test.testOnly rvtng.flexvec.VecGroupThreadControllerSpec
./mill --no-server test.testOnly rvtng.flexvec.FlexVecTopSpec
./mill --no-server test.testOnly rvtng.flexvec.FlexVecInstructionThroughputSpec
./mill --no-server test.testOnly rvtng.flexvec.FlexVecAttentionSpec
./mill --no-server test.testOnly rvtng.flexvec.FlexVecActivationSpec
./mill --no-server test.testOnly rvtng.flexvec.FlexVecRadixSortSpec
```

深度性能对比可用以下命令单独运行：

```bash
RVTNG_SPARSE_HIST_DEPTH=2 ./mill --no-server test.testOnly \
  rvtng.flexvec.SparseMemSpec -- -z 'RadixSort histogram'
RVTNG_RADIX_LSU_DEPTH=4 ./mill --no-server test.testOnly \
  rvtng.flexvec.FlexVecRadixSortSpec
```

## 当前未覆盖项

当前测试尚未覆盖：

- 非法 op 和非法参数的断言触发；
- 非默认 Bank 数量、Bank 深度和 laneWidth 组合；
- MBIST 行为；
- SparseMem 两个 beat 经 `FlexVecTop` 仲裁和路由的完整端到端指令流程；
- 直接读取 SRAM 内部阵列。
