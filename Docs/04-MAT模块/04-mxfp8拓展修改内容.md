# MXFP8拓展修改内容

当前 MXFP8 拓展主要位于 `src/main/scala/rvtng/neomat`，目标是在不破坏原 BF16 MAT/conv 路径的前提下，为 MAT 后端接入 MXFP8-E4M3 的 scale 上下文、scale load 和 DPA scale 输入。当前功能边界是 MXFP8-E4M3；MXFP8-E5M2 只保留 ISA 编码，不作为本轮功能验收目标。

本轮修改继续复用现有 MAT 后端：`ConvTaskGen` 统一生成 MAT/conv 的 load、calc 和 post-process command，`MatExec` 负责 payload tile 与 scale tile 的读取、ack 合并和 DPA 输入连接，`MatPostProcess` 仍负责 C tile 写回与 RMW hazard 处理。

## 协作分支

RTL 侧当前参考版本：

```text
repo:       https://git.rvnpu.cn/rvtng-hw/RVTNG.git
branch:     mxfp8-chisel7
commit log: Add MXFP8 support and migrate to Chisel7
```

host/kernel cosim 侧参考版本：

```text
repo:       https://git.rvnpu.cn/rvnpu/npu-kernels.git
branch:     conv-kernel
commit:     ca199d9
commit log: Add MXFP8 kernel cosim tests
```

协作者复现 MXFP8 cosim 时，需要同时使用上述两个仓库版本。RTL 侧以 `mxfp8-chisel7` 分支 tip 为准，包含 MXFP8 datatype、`setptr`、scale load、scale 合并访存以及 Chisel7/ChiselSim 测试适配。host/kernel 分支中包含 MXFP8 matmul/conv2d kernel、测试入口和 MAT CSR alias。

## 修改总览

MXFP8 拓展包含六类核心变化：

- 数据类型编码从 legacy BF16 约定切换到 8-bit ISA 编码，BF16 使用 `0x02`，MXFP8-E4M3 使用 `0x06`。
- 新增 `tx.mat.setptr` 支持，用于给后续同 group 的 MAT/conv task 设置 A/B scale 基地址。
- MAT CSR 增加 scale stride 字段，GEMM 侧复用 `AScaleStride/BScaleStride`，conv 侧使用完整的 `ScaleWi/Hi/Wk/Hk/CoStride`。
- `ConvTaskGen` 统一覆盖 MAT 与 conv task 生成；MAT 模式通过 `Hi/Hk/Wk/Ho=1`、conv-only stride 置零退化实现。
- `MatExec` 新增 A/B scale tile register，scale load 与 payload load 同步发起，ack 在 payload 和 scale 都到齐后返回。
- `MatScaleRegisters` 支持 byte fallback、连续 scale 合并读和 stride-aligned beat cache，降低 MXFP8 scale 读取端口压力。

## 数据类型与CSR

RTL 侧 `NeoMatDataType.width` 已扩展为 8-bit，当前使用的浮点编码如下：

| 编码 | 名称 | 当前状态 |
|------|------|----------|
| `0x00` | FP32 | 编码保留，不再作为 BF16 解释 |
| `0x02` | BF16 | 已用于 BF16 matmul/conv2d 回归 |
| `0x03` | FP16 | 编码保留 |
| `0x04` | FP8-E4M3 | 编码保留 |
| `0x05` | FP8-E5M2 | 编码保留 |
| `0x06` | MXFP8-E4M3 | 本轮实现并验收 |
| `0x07` | MXFP8-E5M2 | 编码保留，当前不接入功能路径 |

`DataType` CSR 位于 offset 18，位宽为 8。scale stride 使用 offset 19 到 23：

| offset | conv 名称 | GEMM 名称 | 功能 |
|--------|-----------|-----------|------|
| 19 | `ScaleWiStride` | `AScaleStride` | 输入 scale 的 Wi 维步长 / A scale 行步长 |
| 20 | `ScaleHiStride` | 保留 | 输入 scale 的 Hi 维步长 |
| 21 | `ScaleWkStride` | 保留 | kernel scale 的 Wk 维步长 |
| 22 | `ScaleHkStride` | 保留 | kernel scale 的 Hk 维步长 |
| 23 | `ScaleCoStride` | `BScaleStride` | kernel scale 的 Co 维步长 / B scale 列步长 |

当前 scale 元素按 e8m0 byte 存储。送入 DPA 前，RTL 将 8-bit scale byte 解释为 signed value 并扩展到现有 `SInt(9.W)` scale 端口；这只是内部端口适配，不表示 scale 存储元素变成 9-bit。

## setptr指令

MAT task 指令仍按 task class、bank 和 func3 解码：

```text
instWord[31:29] = 001   // MAT task class
instWord[27:25] = bank/group
instWord[14:12] = func3
```

`func3` 当前约定如下：

```text
000 = mm
001 = mma
010 = conv2d
011 = conv2da
100 = setptr
```

`setptr` 不生成普通 compute task。RTL 在 `MatTop` 中识别 `func3=100` 后，按 `instWord[27:25]` 选择 group，把 `rs1Data` 低 `addrWidth` 位保存为 A scale base pointer，把 `rs2Data` 低 `addrWidth` 位保存为 B scale base pointer。后续同 group 的 `mm/mma/conv2d/conv2da` 在 task 发射时 snapshot 对应的 scale base pointer。

`setptr` 的边界约束如下：

- 不进入 `ConvTaskGen`，不分配 load/calc/pp command。
- 不进入 scoreboard，不发起 URAM 访问，不产生普通 `instResp`。
- `setptr` fire 时会 flush `MatScaleRegisters` 的内部 scale cache，避免 scale base 变化后命中旧 cache line。

## Scale地址生成

scale metadata 随 A/B load command 一起传入 `MatExec`。A/B producer 生成 payload 地址的同时生成 scale 地址、scale stride 和 zero padding 信息。

A/input scale 地址：

```text
aScaleAddr = aScaleBase
           + hi * ScaleHiStride
           + wi * ScaleWiStride
           + ciGroup
```

B/kernel scale 地址：

```text
bScaleAddr = bScaleBase
           + co * ScaleCoStride
           + hk * ScaleHkStride
           + wk * ScaleWkStride
           + ciGroup
```

其中 `ciGroup = ci / cK`，对应 MXFP8 按 K group 组织的 scale index。GEMM 模式下，`ScaleHiStride/ScaleWkStride/ScaleHkStride` 置零，地址退化为：

```text
A scale: aScaleBase + m * AScaleStride + kGroup
B scale: bScaleBase + n * BScaleStride + kGroup
```

conv 模式下，A scale 复用 input window 的 zero padding mask；padding 无效 lane 的 scale 值写 0，避免 padding lane 读取或使用无效 scale。

## 执行路径

`MatExec` 中 payload tile 与 scale tile 分开存放：

```text
A payload -> MatTileRegisters
B payload -> MatTileRegisters
A scale   -> MatScaleRegisters
B scale   -> MatScaleRegisters
```

load command 被接受时，payload tile load 与 scale tile load 同时启动。对于非 MXFP8-E4M3 task，`scale.enable=false`，scale tile 不发起 URAM 请求，ack 只等待 payload。对于 MXFP8-E4M3 task，`ldA/ldB ack` 需要 payload ack 与 scale ack 都到齐；如果 scale 数据已在内部 cache 中命中，则通过 `localAck` 直接完成 scale 侧 ack。

DPA 输入连接只对 `DataType == MXFP8-E4M3` 打开：

```text
MXFP8-E4M3 -> dpa.a_scale / dpa.b_scale 使用 loaded scale
其他类型   -> dpa.a_scale / dpa.b_scale 置 0
```

因此 BF16、FP32、普通 FP8 和保留的 MXFP8-E5M2 编码不会意外使用 scale 输入。

## 合并访存

最初的 scale 读取按 byte mode 工作，每个 scale lane 会变成独立 byte 访问。对较大的 MXFP8 matmul，这会让 scale read 的 active-port 流量接近 payload read，明显放大 URAM 端口压力。

当前 `MatScaleRegisters` 支持三种读取模式：

| 模式 | 触发条件 | 行为 |
|------|----------|------|
| byte fallback | 无法合并的普通 stride | 保留原 byte-mode 访问语义 |
| contiguous | `scale.stride == 1` | 把连续 scale lane 合并为对齐 beat 读取 |
| beat cache | stride 按 `channelWidth` 对齐 | 读取并缓存整 beat，后续命中通过 `localAck` 完成 |

合并访存只改变 scale read 的发起方式，不改变 host scale layout，也不改变 `setptr` ABI。cache 在 `setptr` fire 时失效，避免跨 scale base 误命中。

在 `mxfp8_matmul 1536x256x1536 scaled` 这个长规模 case 上，host 侧静态估算显示：

```text
legacy_byte_mode_bytes      = 28311552
merged_cache_active_bytes   = 2949120
payload_read_bytes          = 28311552
scale_read_reduction        = 9.6x
```

这个比例只衡量 scale active-port 读取压力，不等价于端到端加速。实际 cosim 中还有 payload load、MAT 计算、C read/write、DMA/barrier 和 host kernel 调度开销，所以端到端 simulated cycles 的收益明显小于 scale traffic 降幅。阶段性同 shape 对比中，legacy byte-mode 约 `861000` helper cycles，合并访存加 local ack 后约 `771000` helper cycles；进一步 host kernel 调度优化后的接受点为 `751000` helper cycles。

## Host与Kernel

host/kernel 侧改动集中在 `npu-kernels` 的 `conv-kernel` 分支：

```text
include/npu_mat_csr.hpp
kernel/kernel_mxfp8_matmul.cpp
kernel/kernel_mxfp8_conv2d.cpp
test_instructions/test_mxfp8_matmul.cpp
test_instructions/test_mxfp8_conv2d.cpp
```

关键约定：

- BF16 kernel 的 `MAT_DATATYPE` 写入已改为 `BaseNPUInstBuilder::DT_BF16`，不再写 legacy `0`。
- MXFP8-E4M3 kernel 写入 `BaseNPUInstBuilder::DT_MXFP8_E4M3`。
- matmul 写 `MAT_ASCALESTRIDE/MAT_BSCALESTRIDE`，conv 写 `MAT_SCALEWISTRIDE`、`MAT_SCALEHISTRIDE`、`MAT_SCALEWKSTRIDE`、`MAT_SCALEHKSTRIDE` 和 `MAT_SCALECOSTRIDE`。
- MXFP8 kernel 在发射 MAT/conv task 前调用 `__tx_mat_setptr<MAT_GROUP>(0, aScaleBase, bScaleBase)`。

matmul 侧当前包含的测试 kernel：

```text
mxfp8_matmul_16x16x32
mxfp8_matmul_32x32x64
mxfp8_matmul_1536x256x1536_seq
mxfp8_matmul_1536x256x1536
```

conv2d 侧当前包含的测试 kernel：

```text
mxfp8_conv2d_1x1_minimal
mxfp8_conv2d_3x3_fulltile
mxfp8_conv2d_3x3_h8_w32_co32
mxfp8_conv2d_1x1_h8_w64_ci64_co64
mxfp8_conv2d_1x1_h8_w64_ci32_co64
mxfp8_conv2d_1x1_h8_w64_ci64_co32
mxfp8_conv2d_1x1_h4_w64_ci64_co64
```

## Cosim覆盖

已作为当前回归参考的 MXFP8 cosim case 包括：

| case | 模式 | 结果 |
|------|------|------|
| `mxfp8_matmul 16x16x32` | scaled | `Summary: matches=256 diffs=0` |
| `mxfp8_matmul 32x32x64` | scaled | `Summary: matches=1024 diffs=0` |
| `mxfp8_matmul 1536x256x1536` | scaled | `Summary: matches=393216 diffs=0` |
| `mxfp8_conv2d 1x1` | identity | `Summary: matches=256 diffs=0` |
| `mxfp8_conv2d 3x3` | onehot | `Summary: matches=256 diffs=0` |
| `mxfp8_conv2d 3x3_h8_w32_co32` | onehot | `Summary: matches=8192 diffs=0` |
| `mxfp8_conv2d 1x1_h8_w64_ci64_co64` | identity | `Summary: matches=32768 diffs=0` |

基础回归还需要保留 BF16 matmul 与 BF16 conv2d，用于确认 datatype 迁移、统一 task generator 和 scale 旁路没有破坏原路径。

长周期 cosim 建议关闭波形输出。当前 Chisel7/ChiselSim 侧基础检查命令为：

```bash
./mill -i 'rvtng[7.10.0].compile'
./mill -i 'rvtng[7.10.0].tests.testOnly' 'rvtng.neomat.*'
```

## 当前边界

当前公开协作版本的边界如下：

- 已支持 MXFP8-E4M3 的 MAT matmul 路径，并有小规模、多 tile 和长规模 cosim 覆盖。
- 已支持 MXFP8-E4M3 的 conv2d smoke 与部分较大 shape 覆盖，但 conv 性能调优不属于本轮 MXFP8 matmul 合并访存的主验收口径。
- 未实现 MXFP8-E5M2 的功能路径；后续如果启用，需要确认 FP8 multiplier、scale bias 约定和 reference 生成。
- scale 合并访存当前针对 e8m0 byte scale；未来扩展 MXFP4/NVFP4 时，应复用 `MatScaleRegisters` 的模式划分，但不能直接假设相同的 byte layout。
- 干净 RTL 中已去除临时性能统计 counter；需要进一步定位瓶颈时，应重新以独立统计提交加入可审查的 counter，而不是混入功能提交。
