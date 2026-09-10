# SparseMem 时序优化（2026-09-10）

## 报告中的瓶颈

参考报告：
`/workspace/demo_tsmc12/reports/dayan_FlexVecTop-20260909-163542/dayan_FlexVecTop-timing.rpt`。

报告列出的 1000 条负 slack 路径中，476 条涉及 SparseMem，其中 470 条从
`bankRemaining` 寄存器出发。SparseMem 最差 slack 为 −0.21 ns；第一条路径
从 `syncBars_1/bankRemaining_reg[9][0]` 到 lane 24 的 route Queue RAM
时钟门控 latch，data arrival time 为 0.75 ns。

原调度路径串联了最低 lane 选择、selected row 多路选择、逐 lane row 比较、
合并规则、route 空间检查、跨 Bank 消费归并和 Queue 写使能。

## RTL 改动

`src/main/scala/rvtng/uram/SparseMem.scala` 中做了两处组合逻辑重排：

1. 各 lane head 的 row 比较和合并资格判断在 Channel 内并行计算，Bank
   用 `selectedOH` 选择候选合并 mask，再用 `bankRemaining` 限定本请求的
   剩余 lane。row 比较不再等待 selected row 的多路选择。
   最低 lane 优先意味着候选只需包含自身和编号更大的 lane；32 lane 下只需
   496 对 row 比较，由所有 Bank 共用。这个数字是 RTL 比较数量，不是映射面积。
2. route 在请求拆分时与 lane fragment 一起入队，直接记录已知的 `inputBank`。
   Bank 调度不再检查 route 空间，也不再通过跨 Bank 的 `bankFires` 编码 route。
   原报告中 `bankRemaining → route Queue 写使能` 的组合连接因此被移除。

`allTokenLanesReady` 仍保证候选 lane head 属于当前 Bank token。不同请求、
不同 Bank 的 lane 即使 row 相等，也不会被跨请求合并。load 和 binary add
的合并规则保持不变；单 lane binary add 仍携带原始 operand，多 lane binary
add 仍携带 one-mask，交由 Bank 做 PopCount。

每个请求对每条 active lane 只占用一个 route entry，Channel credit 在请求
入口预留，并在整个向量响应时才释放。route 与 fragment 的入队保持原子性，
因此前移 route 不需要增加队列深度。该实现没有增加流水级或调度等待拍，
也没有改变 Bank 的单端口读写和 atomic writeback 时序。

## violators 报告的补充优化

同目录的 `dayan_FlexVecTop-violators.rpt` 靠前条目是 setup 违例，并非
扇出或转换时间约束。前 100 个端点中有 72 个属于 SparseMem：28 个位于
route Queue，44 个位于 lane fragment 的 FastQueue。前 500 个端点中则
分别有 139 个和 255 个。

route Queue 已由第一轮前移入队处理。FastQueue 中还存在以下后半段路径：

```text
consumed -> driver.io.deq.ready -> driver.io.enq.ready
         -> squeue/holder 写使能、squeue deq_ptr
consumed -> waterline 更新使能
```

例如 `FastQueue_3/squeue/.../latch/E` 的到达时间为 0.76 ns；
`FastQueue_14/squeue/deq_ptr_value_reg[1]/D` 为 0.79 ns。这些是原报告的数值。

第二轮将 SparseMem 内部的 lane fragment 和 Bank token 队列替换为
`SparseMemRequestQueue`：两个 front entry，加 `fifoSize - 2` 个 backing
entry。front 使用 `pipe=false, flow=false`，backing 使用
`pipe=true, flow=true`。`fifoSize=2` 时只保留 front。

front 的入队 ready 仅取决于寄存的指针和占用状态，调度侧 `deq.ready`
只驱动 front 的小型出队控制，不再传到 backing 的指针、RAM 写使能或
holder。原 FastQueue 的 waterline 和 holder 在此处也不再存在。
这个变化只作用于 SparseMem，没有修改公共 FastQueue。

front 满时可以先出队一项；下一拍 backing 恢复补充，front 还剩一项，
因此连续出队不会断流。backing 的 flow 保持空队列一拍延迟；pipe 允许
backing 满但 front 有空间时同时移出和接收。总容量、入口满时的反压规则
及输出顺序保持不变。

## 验证

回归包括原有 SparseMem 功能、合并、随机模型、地址、响应顺序、多 Channel
争用、Bank atomic 时序和 histogram 测试，并增加：

- 96 个混合请求持续重叠，随机响应反压，确认 credit 耗尽、ID 顺序和逐 lane 数据；
- 4 个 Bank 各连续发出 40 组请求，覆盖 store 冲突、load 合并、binary add
  合并以及向量边界，每个 Bank 相邻握手间隔必须恰好为一拍；
- 相同调度序列叠加各 Bank 独立反压，检查 mask、row、operand 和 source。

第一轮 9 项测试全部通过，第二轮同样保持以下周期结果：

| 场景 | 修改前 | 修改后 |
| --- | ---: | ---: |
| 默认 depth=5，2048 请求 histogram，总周期 | 4103 | 4103 |
| histogram 请求 stall 周期 | 2046 | 2046 |
| 4 Bank，各 40 组，无反压，含启动总周期 | 44 | 44 |
| 同上，各 Bank 独立反压，含启动总周期 | 68 | 68 |

无反压的调度测试在流水填充后，每个 Bank 连续 40 拍握手，没有在向量边界
插入气泡。该测试使用 depth=16，以持续供给请求并隔离 Bank 调度吞吐；
histogram 和重叠请求测试使用默认 depth=5。

复现命令：

```bash
./mill --no-server test.testOnly \
  rvtng.flexvec.SparseMemSpec rvtng.uram.SparseMemSyncBarSpec
```

本次运行使用项目已有 Scala/Chisel 编译依赖和 ScalaTest Runner，将改动编译到
`/tmp/sparsemem-timing-*` 独立目录，避免等待或干扰正在运行的 Resource 测试。
修改前的类文件已单独保存，前后测试使用相同输入。

第二轮另增加 `SparseMemRequestQueueSpec`，覆盖深度 2、3、5、16，逐拍验证
精确容量、满队列恢复、连续出队、空队列延迟、随机读写和非空时复位。
第二轮共 13 项用例均通过。首次运行中 12 项通过，一项因 Verilator 内部
编译错误未执行；相同 RTL 随后成功编译，受影响的连续调度用例单独重跑通过。

```bash
./mill --no-server test.testOnly \
  rvtng.uram.SparseMemRequestQueueSpec \
  rvtng.uram.SparseMemSyncBarSpec rvtng.flexvec.SparseMemSpec
```

## 综合状态与本地快照

按用户要求，第二轮已停止本次启动的综合，并确认没有遗留进程。
本次没有有效的新 DC slack 或面积结果，结论限于 RTL 结构和仿真验证。

已在 demo 工程准备默认双 Channel SparseMem 的独立前后 RTL 快照和 filelist：

```text
/workspace/demo_tsmc12/.chisel_syn/sparsemem-timing-before/
/workspace/demo_tsmc12/.chisel_syn/sparsemem-timing-after/
```

`sparsemem-timing-round1/` 保留仅做组合重排的第一轮快照。
尝试综合时曾误选 `dayan_SparseMem`，它实际是同名的 MBIST pipeline，
双 Channel 存储模块的生成名称是 `dayan_SparseMem_1`。快照中的 top 和
filelist 已在本地校正，没有重新启动综合。以下旧尝试日志不能作为性能结果：

```text
/workspace/demo_tsmc12/reports/sparsemem-timing-before/dayan_SparseMem-20260910-111332/
/workspace/demo_tsmc12/reports/sparsemem-timing-after/dayan_SparseMem-20260910-111446/
```

两个快照采用相同参数、firtool 选项和 SRAM wrapper，top 均为
`dayan_SparseMem_1`，各自的 `validation/` 中保存本次源文件和测试日志。

应先在相同独立模块边界比较 slack、关键路径和面积；原报告来自整个
FlexVecTop，与独立 SparseMem 的绝对数值不能直接比较。
