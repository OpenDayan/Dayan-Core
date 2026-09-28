# NeoMat GEMM packed-scale 规范

本文定义 NeoMat 的 MXFP8-E4M3/MXFP4 packed-scale 产品接口。文中的地址和
stride 均以 byte 为单位。

## 支持矩阵

| 运算 | BF16/FP8/FP4/SINT4 | MXFP8-E4M3 | MXFP4 |
| --- | --- | --- | --- |
| `mm/mma` | 支持 | 支持 packed scale | 支持 packed scale |
| `conv2d/conv2da` | 支持 | unsupported | unsupported |

数据格式合法性由 `NeoMatDataType.isSupported` 判定。`conv2d/conv2da` 额外要求
A/B 均不使用 MX scale，覆盖 legacy 编码及 A/B 独立格式编码。违反该限制的命令
在 task admission 前报 datatype error 并完成，不进入 task generator、scoreboard
或访存通路；相同的合法 MX 数据格式仍可用于 `mm/mma`。

Packed scale 仅支持 GEMM。卷积窗口复用输入位置，按 kernel tap 展开 A scale
需要复制元素、增加 URAM 占用，不能作为保持原容量的预重排布局。

下述 GEMM 示例采用 16×8 配置；4×8 的 owner 大小由 `MatScaleParams` 派生：

```text
cM=16, cN=8, cK=32
sM=2,  sN=2, sK=16
scale word=32B
A-scale/B-scale=两个互相独立的 strict 1-port channel
```

## Packed-scale ABI

给定逻辑 GEMM：

```text
C[M,N] = A[M,K] * B[N,K]^T
G = ceil(K/32)
Q = ceil(G/4)
A_scale[M,G]
B_scale[N,G]
```

一个 packed word 包含 8 lane、每 lane 4 个连续 K32 group：

```text
byteOffset(lane, groupInWord) = lane * 4 + groupInWord
```

padding lane 和 padding group 均写 UE8M0 identity `0x7f`。

### A layout

一个 A owner 是 `16 lanes * 4 groups = 64B`，由两个 32B word 组成：

```text
aTile       = m / 16
aLane       = m % 16
aWord       = aLane / 8
laneInWord  = aLane % 8
kBlock      = g / 4
groupInWord = g % 4

AScaleBlockStride = ceil(M/16) * 64

AOffset(m,g) =
    kBlock * AScaleBlockStride
  + aTile * 64
  + aWord * 32
  + laneInWord * 4
  + groupInWord

AOwnerAddr(aTile,kBlock) =
    AScaleBase + kBlock * AScaleBlockStride + aTile * 64
```

A owner 固定读取 `AOwnerAddr+0`、`AOwnerAddr+32` 两个 word。

### B layout

一个 B owner 是 `8 lanes * 4 groups = 32B`：

```text
bTile       = n / 8
laneInWord  = n % 8
kBlock      = g / 4
groupInWord = g % 4

BScaleBlockStride = ceil(N/8) * 32

BOffset(n,g) =
    kBlock * BScaleBlockStride
  + bTile * 32
  + laneInWord * 4
  + groupInWord

BOwnerAddr(bTile,kBlock) =
    BScaleBase + kBlock * BScaleBlockStride + bTile * 32
```

B owner 固定读取 `BOwnerAddr` 一个 word。

packed tensor 的精确大小为：

```text
APackedBytes = Q * AScaleBlockStride
BPackedBytes = Q * BScaleBlockStride
```

scale base 和两个 block stride 均为 32B 对齐的软件 ABI。RTL 不检查、修正或
替换地址。

## Payload N/K padding

逻辑 N 用于生成有效 B scale 和最终结果范围；MAT task、B payload 与 C row
使用按 N8 补齐的物理 N：

```text
physicalN      = round_up(logicalN, 8)
MAT_N          = physicalN - 1
B payload rows = physicalN
C row stride   = physicalN * 4B
```

B payload 的无效 row 写零，C 的 padding column 不返回给上层。B scale packer 仍以
`logicalN` 为输入，并把最后一个 owner 的无效 lane 写 `0x7f`。

逻辑 K 只用于生成有效 payload/scale；MAT task 使用物理 K：

```text
MXFP8:
  physicalKElements = round_up(logicalK, 32)
  payloadRowBytes   = physicalKElements

MXFP4:
  physicalKElements = round_up(logicalK, 128)
  payloadRowBytes   = physicalKElements / 2

MAT_K           = physicalKElements - 1
producer taskCi = MAT_K           // inclusive logical-element index
```

payload K tail 写零。scale packer 仍用逻辑 K 计算 `G`/`Q`，最后一个 block 的
无效 group 写 `0x7f`。

## TCSR 与 setptr

| offset | 名称 | 语义 |
| ---: | --- | --- |
| 18 | `DataType` | 16-bit datatype encoding，兼容 legacy 编码 |
| 19 | `AScaleBlockStride` | 相邻 A K128 block plane 的 byte stride |
| 20 | reserved | 无功能影响 |
| 21 | reserved | 无功能影响 |
| 22 | reserved | 无功能影响 |
| 23 | `BScaleBlockStride` | 相邻 B K128 block plane 的 byte stride |

`setptr.rs1`/`setptr.rs2` 分别发布 A/B packed-scale base。每个 physical MAT
group 保存独立指针。合法 task admission 原子快照绝对 base 和 block stride；
后续 setptr 不 flush、不 cancel，也不修改已 admission task 的 live owner。

## Producer metadata

每个 scaled payload load 同拍携带：

```text
ownerAddr : owner 的绝对 packed-scale byte address
ownerId   : resident window 内的物理 owner index
groupSel  : MXFP8 group 0..3；MXFP4 固定 0
ownerLast : 当前命令是否关闭 owner
```

owner index：

```text
streamId = A local-M-subtile/16 或 B local-N-subtile/8
MXFP8 residentBlock = K32-slot-within-window / 4
MXFP4 residentBlock = K128-slot-within-window
ownerId = streamId * sK + residentBlock
```

`groupSel==0` 是 owner first event。MXFP8 的完整 owner 在 group3 关闭；最终
partial owner 在任务最后一个实际 group 关闭。MXFP4 的每个命令同时为 first 和
last。owner 地址只通过 admission 快照、循环边界加法递推和固定 owner byte offset
生成。

## ScaleRegister 状态

每侧 payload slot 只保存：

```text
slotOwner : 5 bit
slotGroup : 2 bit
```

每侧 32 个 owner 各保存：

```text
entryLive     : 1 bit
entryReady    : 1 bit
entryClosed   : 1 bit
entryRefCount : 3 bit
```

continuation 的硬件 gate 仅为：

```text
entryLive(ownerId) && !entryClosed(ownerId)
```

open owner 允许 refcount 暂时为零。closed owner 在最后一个引用 release 后释放；
同拍 final release 与新 first event 允许复用同一 owner，新分配状态优先。

默认 resident semantic metadata 为：

```text
每侧 slot metadata  = 32 * 7 bit = 28B
每侧 owner metadata = 32 * 6 bit = 24B
A+B                               = 104B
```

element storage 固定为 A `32*64B=2KiB`、B `32*32B=1KiB`，总计 3KiB。
MatExec ordered join、瞬态 issue descriptor 和 URAM transport queue 单独计数。

ScaleRegister 不保存 slot valid、datatype、lane mask、owner address/tag、response
bitmap、generation、flush、future-last-slot 或 ack FIFO。

## Load、read 与 release

A/B 分别实例化一个 dedicated scale leaf；每个 leaf 只有一个 active URAM port，
full-word byte-enable，无 swizzle、byte mode、source id 或 source arbiter。channel 保持
request acceptance order 到 response order。

A response identity 为 `ownerId+position`，B response identity 为 `ownerId`。A 的
position1 response、B 的 position0 response 将 owner 置 ready。element storage 每个
32B word 是一个逻辑 1R1W bank，允许 fill 与 calc read 并行。

同步 read 使用 `slotOwner/slotGroup`：

```text
raw4[q] = wordData[laneInWord*4 + q]
MXFP4 output[0..3] = decode(raw4[0..3])
MXFP8 output[0]    = decode(raw4[slotGroup]), output[1..3]=0
decode(raw)        = signed9(raw) - 127
```

A scale release 与最后一个 A SRAM read 对齐延迟 3 拍；B 对齐延迟 1 拍。plain
datatype 的 payload release 不访问 ScaleRegister。

## MatExec admission 与 ordered join

scaled load 的 payload slot write、scale bind 和 join allocation 必须同拍原子 fire；
ScaleRegister 反压直接反压 payload load，不设置 scale-bind queue。

每侧 ordered join 保存：

```text
slotUsesScale[32]
payloadDone[32]
joinHead[5]
joinCount[6]
```

head slot 在 payload complete 且 plain 或其 owner ready 时 ack。producer 按 modulo
slot order 分配，因此 head 只递增，无 allocation-order payload queue；ScaleRegister
通过组合 `queryReady` 取代 scale completion bitmap。

默认两侧 join state 为 150bit；A/B issue descriptor 为 87bit；同步 read selector 为
4bit。它们与 832bit resident metadata 合计 1073bit（134.125B），不含 URAM channel
transport storage。

## Kernel/host ABI

host 只公开 GEMM layout API：`group_count`、`block_count`、
`gemm_physical_n`、两种 `payload_row_bytes`、A/B `block_stride/bytes/offset`
及 `pack_gemm_a/b`。
不公开 Conv scale size、stride、offset 或 pack API。

局部 tile DMA 按 K block plane 传输：

```text
rows          = block_count(localLogicalK)
row_bytes     = localBlockStride
input_stride  = fullBlockStride
output_stride = localBlockStride
source       += globalKBlock*fullBlockStride + globalLaneTile*ownerBytes
```

K tile 起点为 K128 对齐；非最终 K tile 长度为 K128 对齐；最终 K tile 使用本文
定义的 payload/scale padding。DMA 完成后才发布对应 setptr 和 MAT task。

throughput/cosim 产品列表包含 BF16、FP8、FP4、SINT4 的 GEMM/Conv，以及
MXFP8/MXFP4 GEMM；不包含 MXFP8/MXFP4 Conv。
