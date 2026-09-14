# FlexVec VecALU 测试方案

## 测试目标

验证 VecALU 六个计算 Group 的：

- 指令计算结果。
- 固定流水延迟。
- 16个 lane 数据正确性。
- 写回端口与目标地址对齐。
- 不同 Group 并行执行能力。
- Reset、空泡和持续负载下的稳定性。

## 验证方法

测试为每条输入指令建立软件参考结果，并按 Group 延迟记录预期返回周期：

| Group | 功能 | 延迟 |
| ---: | --- | ---: |
| 0 | Mux、Min/Max、Compare | 1拍 |
| 1 | FP32 Add/Sub | 4拍 |
| 2 | FP32 Mul、UInt Mul24 | 4拍 |
| 3 | Integer、Shift、Bitwise | 1拍 |
| 4 | SFU | 10拍 |
| 5 | Convert | `max(convertRatio + 3, 5)` 拍 |

每拍使用 Scoreboard 检查：

- 对应 Group 的 `valid` 是否在正确周期拉高。
- `dstAddr` 是否与原请求一致。
- 16个 lane 的输出是否正确。
- 无预期响应的写口是否保持无效。
- Compare 是否通过 `scalarResult` 返回16位掩码。

除 SFU 外均进行逐 bit 精确比较；SFU 使用软件数学模型并允许8%的绝对或相对误差。

## 1. 各 Group 定向测试

逐个测试所有已经实现的指令：

- Group 0：Mux、整数/浮点 Compare、整数/浮点 Min/Max。
- Group 1：FP32 Add、Sub。
- Group 2：FP32 Mul、无符号低24位乘法。
- Group 3：整数加减、循环移位、逻辑/算术移位及16种 Bitwise 真值表。
- Group 4：Log2、Exp2、Sin、Cos、RSqrt、Rcp。
- Group 5：S32/FP32、FP16/FP32、BF16/FP32 双向转换，以及 BF16 转 MXFP8/MXFP4。

定向数据包含0、负数、最大/最小整数、移位量31、正负浮点数等边界情况。每条指令执行后排空流水线，便于定位具体 opcode 的功能或延迟错误。

## 2. 受约束的多 Group 混合随机测试

连续运行180个随机调度周期，随机生成：

- Group及其内部指令。
- 16个 lane 输入数据。
- 立即数、标量掩码和目标地址。

使用固定随机种子 `0x5eed`，保证失败可以重复。

测试遵守上游约束：同一个 Group 的上一条请求返回前，不再向该 Group 发送新请求；不同 Group 可以同时工作。

重点验证：

- 多个不同延迟流水线能够并行执行。
- 多个 Group 可以在同一拍从各自写口返回。
- 请求不会丢失、重复或错误写回。
- 数据、valid和目标地址始终保持对齐。

## 3. Reset与空泡传播测试

在无请求、单请求和 Reset 场景下检查控制信号：

- 连续空泡期间所有输出 `valid` 必须保持为0。
- 单条请求只允许产生一次响应。
- 流水线排空后不能重复输出旧结果。
- Reset 必须清空所有 Group 的 valid 流水线。
- Reset 释放后不能出现伪响应。

该测试特别验证了 SFU 外层带复位的9拍 valid pipeline。

## 4. 多 Group 同拍写回与地址对齐测试

根据各 Group 延迟反向安排请求发送周期，使以下 Group 在同一个目标周期返回：

- 10拍 SFU。
- 4拍 FP Add。
- 5拍 Convert（`convertRatio=1`）。
- 1拍 Integer。

各请求使用不同的 `dstAddr` 和数据模式。目标周期同时检查四个写回端口的 valid、地址和16个 lane 数据，用于发现流水级数或地址延迟不一致的问题。

## 5. 浮点特殊值测试

单独构造普通随机测试难以稳定覆盖的 IEEE-754 特殊值：

- `+0`、`-0`。
- `+Infinity`、`-Infinity`。
- 特殊运算产生的 NaN。

覆盖 FP Add、FP Mul、Float Compare 和 FP32转BF16。确定结果进行 bit-exact 比较；NaN 使用规范化编码比较，不要求 Java 与 HardFloat 保留相同 payload。

## 6. 500周期持续压力测试

在同 Group 不重入的约束下持续运行500个调度周期，每拍尽可能发送一条随机请求。

该测试运行时间远大于最长的10拍 SFU 流水线，用于验证长期并行工作时：

- 每个请求恰好返回一次。
- 不发生请求丢失、重复响应或额外响应。
- 不同 Group 的数据和地址不会串扰。
- 测试结束后所有流水线能够正常排空。
- 所有已实现 opcode 至少被覆盖一次。

## 7. MXFP8/MXFP4 转换

FlexVec Convert 操作码 `6` 为 BF16 → MXFP8 E4M3，`7` 为 BF16 → MXFP4 E2M1。
两者使用同一个 `CvtBF16_MXFP`，共用最大 scale 归约流水，分别生成 FP8/FP4 编码。
指令中的 `rm=0..4` 均合法，MXFP 转换固定向零截断；`rm=5..7` 仍拒绝解码。

每个 SubCore 的 16 个 32-bit 输入 word 连续存放 32 个 BF16，低半字在前，组成独立 K32 块。
输出占一个向量寄存器，各 SubCore 的写回布局如下：

| 输出位置 | MXFP8 | MXFP4 |
| --- | --- | --- |
| word 0～3 | FP8 元素 0～15 | FP4 元素 0～31 |
| word 4～7 | FP8 元素 16～31 | 0 |
| word 8 | E8M0 scale，零扩展到 32 bit | E8M0 scale，零扩展到 32 bit |
| word 9～15 | 0 | 0 |

元素按 byte/nibble 从低位到高位排列。每块 scale 是使所有有限正规输入落入目标范围的
最小二次幂，指数限制在 `[-127, 127]`；没有有限正规输入时 scale 为 1（E8M0 编码 `127`）。
BF16 非正规数清零并保留符号。MXFP4 的 Inf/NaN 按符号饱和为 ±6；MXFP8 保持原有
Inf 饱和、NaN 编码规则。

底层转换延迟为 5 拍。FlexVec 写回对齐到 `max(convertRatio + 3, 5)` 拍，
请求最小间隔为 `convertRatio`，与其他 Convert 指令共用调度契约。

ChiselSim 覆盖：

- `VecGroupDecoderSpec`：全部 8 个转换操作码、合法和保留 `rm`、目标 ALU 和延迟。
- `VecALUSpec`：`convertRatio=1/2/4/8/16` 下的 FP4/FP8 全部输出 word、
  数据/scale/地址对齐、特殊值、截断边界、混合普通转换、空拍和最小发射间隔。
- `FlexVecInstructionThroughputSpec`：通过 `ClockHandsBuilder` 构造并解码操作码 7。
- `FlexVecInstructionFunctionalSpec`：通过完整 `FlexVecTop` 执行并存回 URAM，
  覆盖全部 8×5 个转换操作码/`rm` 组合，以及各 SubCore 不同 scale、不同元素排列、
  FP4 → FP8 → FP4 指令切换后的三次独立存储。
- `CvtMxfpSpec`：底层两种格式遍历全部 BF16 编码，与独立数值集合参考模型比对。

## 测试命令

```bash
./mill --no-server test.testOnly rvtng.flexvec.VecALUSpec rvtng.flexvec.VecGroupDecoderSpec

RVTNG_FLEXVEC_FUNCTIONAL_FILTER=convert. ./mill --no-server test.testOnly rvtng.flexvec.FlexVecInstructionFunctionalSpec

./mill --no-server test.testOnly rvtng.flexvec.FlexVecInstructionThroughputSpec -- -z "decode every supported"
```
