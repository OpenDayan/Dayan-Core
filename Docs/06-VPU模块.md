# 向量处理单元 (VPU)

向量处理单元 (Vector Processing Unit, VPU) 是 RVTNG NPU 的重要组成部分，负责高效的逐元素向量运算、归约操作和特殊函数计算。

## 模块概述

VPU 模块位于 `src/main/scala/rvtng/vpu/` 目录，主要文件包括：

| 文件 | 说明 |
|------|------|
| `VPUTop.scala` | VPU 顶层模块 |
| `VPUwrapper.scala` | VPU 包装器 |
| `GemminiISA.scala` | Gemmini 指令集架构定义 |
| `TcsrUnit.scala` | 线程控制和状态寄存器单元 |
| `VpuScoreboard.scala` | VPU 计分板 |
| `Util.scala` | 通用工具函数 |
| `Arithmetic.scala` | 算术运算 trait |
| `ElewiseUnit.scala` | 逐元素操作单元 |
| `ElewiseFpOp.scala` | 浮点逐元素操作 |
| `ElewiseIntOp.scala` | 整数逐元素操作 |
| `ElewiseConvertOp.scala` | 逐元素转换操作 |
| `ElewiseReduceOp.scala` | 逐元素归约操作 |

## VpuParams 参数定义

### 参数结构

```scala
case class VpuParams(
  row_width: Int = 512,        // 行位宽
  lane_width: Int = 16,        // 通道宽度
  align_to: Int = 32,           // 对齐字节数
  reservation_station_entries: Int = 16, // 保留站大小
  uramAddrBits: Int = 24,       // URAM 地址位宽
  sourceBits: Int = 8,          // 源 ID 位宽
  uramPortPerChannel: Int = 4   // URAM 端口/通道
)
```

### 参数说明

| 参数 | 说明 | 默认值 |
|------|------|--------|
| row_width | 向量行的位宽 | 512 |
| lane_width | VPE 通道宽度 | 16 |
| align_to | 内存对齐字节 | 32 |
| reservation_station_entries | 保留站条目数 | 16 |
| uramAddrBits | URAM 地址位宽 | 24 |
| sourceBits | 事务 ID 位宽 | 8 |
| uramPortPerChannel | URAM 端口/通道 | 4 |

## VPUTop 顶层模块

### 模块接口

```scala
class VPUTop[T <: Data](params: VpuParams) extends Module {
  // 指令接口
  val instReq = IO(Flipped(Decoupled(new TensorInst())))
  val instResp = IO(Decoupled(new TensorResp()))
  val sbComp  = IO(Decoupled(new ScoreboardComp()))

  // URAM 读口
  val uramRReq  = IO(Vec(uramPort, Decoupled(...)))
  val uramRResp = IO(Flipped(Vec(uramChannel, Decoupled(...))))

  // URAM 写口
  val uramWReq = IO(Vec(uramPort, Decoupled(...)))
  val uramWData = IO(Output(Vec(uramPort, UInt(64.W))))
  val uramWResp = IO(Flipped(Vec(uramChannel, Decoupled(...))))
}
```

### 子模块结构

```
┌─────────────────────────────────────────────────────────┐
│                       VPUTop                         │
├─────────────────────────────────────────────────────────┤
│  ┌──────────┐   ┌──────────┐   ┌──────────┐          │
│  │  TCSR    │   │  VPU     │   │   SB     │          │
│  │  Unit    │   │ Wrapper  │   │ Scoreboard│         │
│  └────┬─────┘   └────┬─────┘   └────┬─────┘          │
│       │               │               │                 │
│       └───────┬───────┴───────────────┘                 │
│               │                                      │
│  ┌────────────┴────────────┐                         │
│  │     指令队列 (Queue)   │                         │
│  └────────────┬────────────┘                         │
│               │                                      │
│  ┌────────────┴────────────┐                         │
│  │    VPU 核心单元         │                         │
│  │  ┌──────────────────┐  │                         │
│  │  │  Elementwise    │  │                         │
│  │  │     Unit        │  │                         │
│  │  └──────────────────┘  │                         │
│  │  ┌──────────────────┐  │                         │
│  │  │   Reduce Unit   │  │                         │
│  │  └──────────────────┘  │                         │
│  │  ┌──────────────────┐  │                         │
│  │  │      SFU       │  │                         │
│  │  └──────────────────┘  │                         │
│  └───────────────────────┘                         │
└─────────────────────────────────────────────────────────┘
```

### 关键组件

#### TcsrUnit (线程控制单元)

负责线程控制和管理：

```scala
private val TU = Module(new TcsrUnit(64, 32, params))
```

功能：
- 接收 RoCC 指令
- 解码向量指令
- 管理线程状态

#### 指令队列

用于缓冲解码后的指令：

```scala
private val instQueue = Module(new Queue(
  new GemminiCmd(reservation_station_entries),
  8, entries = 8, false, false, true
))
```

#### VPUwrapper

VPU 的包装模块，包含实际的处理逻辑：

```scala
private val VPU = Module(new VPUwrapper(params))
```

## 指令集 (GemminiISA)

### 指令格式

VPU 使用 Gemmini 指令集格式：

```scala
class RoCCInstruction extends Bundle {
  val funct = UInt(7.W)
  val rs2 = UInt(5.W)
  val rs1 = UInt(5.W)
  val xd = UInt(1.W)
  val xs1 = UInt(1.W)
  val xs2 = UInt(1.W)
  val rd = UInt(5.W)
  val opcode = UInt(7.W)
}
```

### 指令类型

| 指令 | funct | 说明 |
|------|--------|------|
| LOAD | 0x00 | 加载向量 |
| STORE | 0x01 | 存储向量 |
| CONFIG | 0x02 | 配置 VPU |
| FLUSH | 0x03 | 刷新缓冲区 |

### 命令结构

```scala
class GemminiCmd extends Bundle {
  val cmd = new RoCCInstruction
  val rob_id = UInt(8.W)
  val tcfgrs = UInt(32.W)
  val from_conv_fsm = Bool()
  val from_matmul_fsm = Bool()
}
```

## 逐元素操作 (ElewiseUnit)

### 支持的操作

| 操作类别 | 具体操作 |
|----------|----------|
| 算术运算 | 加、减、乘、除 |
| 比较运算 | 等于、不等于、大于、小于 |
| 逻辑运算 | 与、或、非、异或 |
| 位运算 | 移位、位与、位或 |

### ElewiseFpOp (浮点操作)

支持的浮点操作：

```scala
// 浮点加法
val fadd = Module(new FPAdd(params.exp, params.frac))

// 浮点乘法
val fmul = Module(new FPMul(params.exp, params.frac))

// 浮点除法
val fdiv = Module(new FPDiv(params.exp, params.frac))
```

### ElewiseIntOp (整数操作)

支持的整数操作：

```scala
// 整数加法
val iadd = op1 + op2

// 整数乘法
val imul = op1 * op2

// 整数除法
val idiv = op1 / op2
```

### ElewiseConvertOp (类型转换)

支持的数据类型转换：

| 源类型 | 目标类型 | 转换模块 |
|--------|----------|----------|
| FP8 | FP32 | `FP8E4M3ToFP32` |
| BF16 | FP32 | `BF16ToFP32` |
| FP32 | FP8 | `FP32ToFP8E4M3` |
| FP32 | BF16 | `FP32ToBF16` |

## 归约操作 (ElewiseReduceOp)

### 归约类型

| 归约操作 | 说明 |
|----------|------|
| SUM | 向量元素求和 |
| MAX | 向量元素最大值 |
| MIN | 向量元素最小值 |
| MEAN | 向量元素平均值 |
| NORM2 | 欧几里得范数 |

### 归约网络

使用树形归约网络提高效率：

```
输入: [x0, x1, x2, x3, x4, x5, x6, x7]
  │
  ├─[x0+x1]─┐
  │          ├─[(x0+x1)+(x2+x3)]─┐
  ├─[x2+x3]─┤                  │
  │          └───────────────────┤──→ 结果
  ├─[x4+x5]─┐                  │
  │          ├─[(x4+x5)+(x6+x7)]─┤
  └─[x6+x7]─┘                  │
             └───────────────────┘
```

### 归约实现

```scala
// 树形归约
def reduceTree[T <: Data](data: Vec[T])(op: (T, T) => T): T = {
  if (data.length == 1) {
    data(0)
  } else {
    val half = data.length / 2
    val left = data.take(half).reduceTree(op)
    val right = data.drop(half).reduceTree(op)
    op(left, right)
  }
}
```

## 特殊函数单元 (SFU)

### SFU 类型

| SFU | 功能 | 模块 |
|-----|------|------|
| SFUExp | 指数函数 e^x | `SFUFPExp` |
| SFULog | 对数函数 ln(x) | `SFULog` |
| SFUSqrt | 平方根 sqrt(x) | `SFUInvSqrt` |
| SFURcp | 倒数 1/x | `SFURcp` |
| SFURelu | ReLU 激活 | `SFURelu` |
| SFUSinCos | 正弦/余弦 | `SFUSinCos` |

### SFUFPExp (指数函数)

实现 e^x 函数：

```scala
class SFUFPExp extends Module {
  val io = IO(new Bundle {
    val in = Flipped(Decoupled(new FPData))
    val out = Decoupled(new FPData)
  })
  // 使用查表法实现指数函数
}
```

### SFUInvSqrt (倒数平方根)

实现 1/sqrt(x) 函数，使用牛顿迭代法：

```scala
class SFUInvSqrt extends Module {
  // 牛顿迭代: x_{n+1} = x_n * (3 - a * x_n^2) / 2
}
```

### SFURcp (倒数)

实现 1/x 函数：

```scala
class SFURcp extends Module {
  // 使用牛顿迭代或查表法
}
```

### SFUSinCos (正弦/余弦)

实现 sin(x) 和 cos(x) 函数：

```scala
class SFUSinCos extends Module {
  // 使用 CORDIC 算法或多项式逼近
}
```

## VSFU (向量特殊函数单元)

### 功能说明

VSFU 对向量中的每个元素应用特殊函数。

```scala
class VSFU(params: VpuParams) extends Module {
  val io = IO(new Bundle {
    val in = Flipped(Decoupled(new VecData))
    val out = Decoupled(new VecData)
    val func = Input(VecFunc())  // 函数类型
  })
}
```

### 流水线设计

VSFU 采用流水线设计提高吞吐量：

```
输入向量 → [SFU1] → [SFU2] → ... → [SFUN] → 输出向量
```

## TcsrUnit (线程控制单元)

### 功能说明

管理线程的创建、调度和完成。

### CSR 寄存器

| 寄存器 | 说明 |
|--------|------|
| vstart | 向量起始元素 |
| vlen | 向量长度 |
| vlmax | 最大向量长度 |
| vsew | 向量元素宽度 |
|位|

## VpuScoreboard

### 功能说明

跟踪向量指令的执行状态。

### 计分板条目

```scala
class VpuScoreboardEntry extends Bundle {
  val robId = UInt(8.W)
  val elementsLeft = UInt(16.W)
  val completed = Bool()
}
```

## 数据格式

### FP8 (E4M3 格式)

8 位浮点数格式：

```
[7:6:5:4:3:2:1:0]
 S  EEEEE MMM
```

- S: 符号位 (1位)
- E: 指数 (5位，偏置 15)
- M: 尾数 (3位，隐含位)

### BF16 (脑浮点)

16 位浮点数格式：

```
[15:14:13:12:11:10:9:8:7:6:5:4:3:2:1:0]
 S  EEEEEEEE MMMMMMMMMMMMM
```

- S: 符号位 (1位)
- E: 指数 (8位，偏置 127)
- M: 尾数 (7位)

### FP32

标准的 32 位 IEEE 754 浮点数。

## URAM 访问

### 读操作

```scala
// 读请求
uramRReq(i).valid := VPU.io.srams.read.req.valid
uramRReq(i).bits.address := address
uramRReq(i).bits.id := transactionId
uramRReq(i).bits.byteEnable := 0xFF

// 读响应
data := uramRResp(0).bits(i).data
```

### 写操作

```scala
// 写请求
uramWReq(i).valid := VPU.io.srams.write.valid
uramWReq(i).bits.address := address
uramWReq(i).bits.id := transactionId
uramWReq(i).bits.byteEnable := byteEnable
uramWData(i) := writeData

// 写响应
uramWResp(i).ready := true.B
```

## 性能分析

### 吞吐量

```
元素/周期 = lane_width / element_size
带宽 = row_width / cycle_time
```

### 延迟

| 操作 | 延迟 (周期) |
|------|-------------|
| 加载 | 5-7 |
| 逐元素算术 | 2-4 |
| 归约 | O(log(n)) |
| 特殊函数 | 8-16 |

## 测试

### 单元测试

```bash
# 编译测试
make VPUTestTop

# 运行测试
./build/VPUTestTop/out/VPUTestTop
```

### 测试场景

- **逐元素运算**: 加、减、、除
- **归约运算**: 求和、最大值、最小值
- **类型转换**: FP8↔FP32、BF16↔FP32
- **特殊函数**: 指数、对数、平方根

## 使用示例

### 逐元素加法

```scala
// 设置操作数
vucfg.vs1 := 0x1000  // 向量1地址
vucfg.vs2 := 0x2000  // 向量2地址
vucfg.vd  := 0x3000  // 目标地址
vucfg.vl  := 64       // 向量长度

// 发送指令
inst.instWord := ELEM_ADD
inst.rs1Data := vucfg.vs1
inst.rs2Data := vucfg.vs2
inst.rdData  := vucfg.vd
```

### 向量归约

```scala
// 设置归约参数
vucfg.vs1 := 0x1000  // 输入向量地址
vucfg.vd  := 0x2000  // 标量结果地址
vucfg.vl  := 64       // 向量长度

// 发送归约指令
inst.instWord := REDUCE_SUM
inst.rs1Data := vucfg.vs1
inst.rdData  := vucfg.vd
```

### 特殊函数

```scala
// 设置 SFU 参数
vucfg.vs1 := 0x1000  // 输入向量地址
vucfg.vd  := 0x2000  // 输出向量地址
vucfg.vl  := 64       // 向量长度

// 发送 SFU 指令
inst.instWord := SFU_EXP
inst.rs1Data := vucfg.vs1
inst.rdData  := vucfg.vd
```
