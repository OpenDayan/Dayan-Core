# SparseMem 测试验证说明

本文档说明 `src/test/scala/rvtng/flexvec/SparseMemSpec.scala` 中 SparseMem 的验证方法。

## 测试配置

测试实例化的 SparseMem 参数是：

```scala
laneCount = 64
bankCount = 32
entriesPerBank = 64
```

因此：

- `mask` 是 64 bit。
- sparse memory 总容量按 word 计是 `32 * 64 = 2048`。
- 低 5 bit 是 bank index。
- 更高位是 row index。

测试命令：

```bash
./mill --no-server test.testOnly rvtng.flexvec.SparseMemSpec
```

## 总体验证结构

测试分成两部分：

1. 定向测试。
2. 随机模型对比测试。

定向测试用于覆盖明确、容易出错的结构场景。

随机模型对比测试用于覆盖更多地址、mask、op 和冲突组合。

当前测试没有直接 peek SparseMem 内部 SRAM 存储阵列，而是通过外部接口端到端验证：

- 每条指令都检查 `resp.bits.outData`。
- SRAM 内容通过后续 `load` 或 `atomic` 间接验证。

## 定向测试覆盖内容

定向测试覆盖以下场景。

### 初始化 store

先通过 store 写入已知数据：

```text
addr 0  -> 100
addr 1  -> 101
addr 32 -> 132
addr 33 -> 133
```

这些数据用于后续 load 验证。

### load 同地址 group 广播

多个 lane 访问同一个 sparse memory 地址：

```text
lane0 -> addr 0
lane1 -> addr 0
```

期望两个 lane 都返回同一个 oldData：

```text
lane0 = 100
lane1 = 100
```

这验证：

```text
同 bank 同 row 的 load 可以合并，只读一次，并广播给 group 内所有 lane。
```

### load 同 bank 不同 row 多轮处理

在 32 bank 配置下：

```text
addr 0  和 addr 32 属于同一个 bank，但 row 不同。
addr 1  和 addr 33 属于同一个 bank，但 row 不同。
```

测试会同时发这些 lane，期望最终都能返回正确值。

这验证：

```text
同 bank 不同 row 不能同一轮合并，会回到 dispatch 分多轮处理。
```

### mask=0 passthrough

未置 mask 的 lane 不访问 SparseMem，输出应该保持输入 `inData`。

测试中：

```text
lane4 = 0xdeadbeef
lane7 = 0x12345678
```

这两个 lane 的 mask 为 0，期望输出仍然是原值。

### store 同地址不同数据

同一个 store 指令中，多个 lane 写同一个地址，但数据不同：

```text
lane2 -> addr 2, data 222
lane5 -> addr 2, data 555
lane9 -> addr 2, data 999
```

当前 SparseMem 语义是：

```text
同 bank 同 row 的 store group 可以合并。
如果 group 内数据不同，写代表 lane 的数据。
代表 lane 由 PriorityEncoder 选择。
```

因此这里期望最终写入：

```text
addr 2 = 222
```

后续通过 load addr 2 验证写回结果。

### atomic add group reduce

先初始化：

```text
addr 6 = 10
```

然后执行：

```text
lane0 -> addr 6, add 1
lane1 -> addr 6, add 2
lane2 -> addr 6, add 3
```

期望 atomic 输出 oldData：

```text
lane0 = 10
lane1 = 10
lane2 = 10
```

同时写回：

```text
addr 6 = 10 + 1 + 2 + 3 = 16
```

后续通过 load addr 6 验证写回值。

### atomic and/or/xor

测试分别覆盖：

```text
int32.and
int32.or
int32.xor
```

每个 atomic 测试都验证两件事：

1. atomic 指令输出的是 oldData。
2. 后续 load 能读到 reduce 后写回 SparseMem 的新值。

## 随机模型对比

随机部分使用 Scala reference model 维护一份 `modelMem`。

模型语义和当前 SparseMem 设计一致：

### load

对于同一个地址的所有 active lane：

```text
oldData = modelMem(addr)
outData(lane) = oldData
```

### store

对于同一个地址的 store group：

```text
repLane = group 中编号最小的 lane
modelMem(addr) = inData(repLane)
```

这对应硬件中的代表 lane 选择。

### atomic add/and/or/xor

对于同一个地址的 atomic group：

```text
oldData = modelMem(addr)
outData(group lanes) = oldData
operand = reduce(inData(group lanes))
modelMem(addr) = oldData op operand
```

不同 op 的 reduce 规则：

```text
add: sum(group operands)
and: bitwise and(group operands)
or : bitwise or(group operands)
xor: bitwise xor(group operands)
```

## 随机数据生成

随机测试先初始化一个地址池：

```text
addr 256 until 384
```

这样做的原因是：

```text
避免依赖 SRAM 未初始化值。
```

初始化后，随机生成 80 条 sparse 指令。

随机内容包括：

- op：`load/store/add/and/or/xor`
- active lane 数量
- active lane 分布
- `baseAddr`
- `offset`
- `inData`

地址生成会刻意制造冲突：

- 一部分 lane 访问同一个 hot address，用于覆盖同 bank 同 row group。
- 一部分 lane 访问同一个 bank 的不同 row，用于覆盖多轮 dispatch。
- 一部分 lane 随机访问地址池内其他地址。

## 如何比较正确性

每条随机指令执行时，测试按以下顺序进行：

1. Scala model 根据当前 `modelMem`、op、offset、mask、inData 计算 expected output。
2. Scala model 同步更新自己的 `modelMem`。
3. DUT 执行同一条 sparse 指令。
4. 测试等待 `resp.valid`。
5. 读取所有 64 个 lane 的 `resp.bits.outData`。
6. 逐 lane 比较 DUT output 和 model expected output。

对应测试 helper 是：

```scala
checkedOp(...)
```

它内部执行：

```scala
expected = modelOp(...)
actual = runOp(...)
expectVec(actual, expected)
```

## SRAM 内容如何验证

测试没有直接读取内部 SRAM 存储阵列。

SRAM 内容通过后续指令间接验证：

```text
store/atomic 修改 DUT SRAM
model 同步修改 modelMem
后续 load/atomic 再访问同一地址
如果 DUT SRAM 写错，后续 outData 会和 model expected 不一致
```

因此：

```text
resp.outData 是直接验证。
SRAM 内容是通过后续访问间接验证。
```

## 当前覆盖边界

当前测试已经覆盖：

- 64 lane mask
- 32 bank
- 64 entry per bank
- load/store/atomic 六种 op
- group 合并
- 同 bank 不同 row 多轮处理
- mask=0 passthrough
- store group 数据不同
- atomic add/and/or/xor reduce
- 随机 op 混合序列

当前测试没有覆盖：

- 非法 op。
- 地址越界错误检查。
- 不同 SparseMem 参数组合。
- 直接 peek 内部 SRAM 存储阵列。

