# conv拓展修改内容

本文记录 `src/main/scala/rvtng/neomat` 的卷积扩展及 RMW 修复。当前 GEMM/MM/MMA 与 `conv2d/conv2da` 均由 `MatTop` 转换为 `MatTask`，通过同一个 `MatTaskGen` 驱动 `MatExec`、`MatPostProcess` 和 URAM 通道。现行实例关系见 [矩阵处理单元](01-MAT模块.md)。

## 早期协作分支

以下分支和提交说明记录最初的卷积扩展交付，供追溯该阶段实现。

RTL 侧参考版本：

```text
repo:       https://git.rvnpu.cn/rvtng-hw/RVTNG.git
branch:     conv-extend
commit log: Complete conv extension and fix RMW hazards
```

host/kernel cosim 侧参考版本：

```text
repo:       https://git.rvnpu.cn/rvnpu/npu-kernels.git
branch:     conv-kernel
commit log: Add conv kernel cosim tests
```

`conv-extend` 当时包含 RTL 侧 conv 扩展、共享后端路由以及 RMW hazard 修复；`conv-kernel` 包含设备侧 conv kernel、host 侧 `test_bf16_conv2d` 测试入口，以及必要的 MAT conv CSR alias。复现该阶段的 cosim 需要配套使用这两个分支的对应版本。

## 修改总览

conv 拓展包含四类核心变化：

- `MatTop` 解码扩展：识别 `conv2d/conv2da` task，并把它们路由到 `MatTaskGen`。
- `MatTaskGen` 数据流：根据 conv CSR 配置展开 input tile load、kernel tile load、calc command 和 output tile post-process command。
- 统一后端调度：GEMM 和卷积复用一套 task generator，ack/release/ppAlloc 直接连接，原来的双 generator owner 路由已删除。
- `MatPostProcess` RMW 修复：处理 `clear=false` 对同一 C tile 快速重复访问时的 RAW hazard。

设计边界仍尽量保持在 `neomat` 内部；host/kernel 侧改动只用于真实 cosim 覆盖，不承担 RTL 功能修复。

## 指令编码与CSR

MAT task 指令按 task class、bank 和 func3 解码：

```text
instWord[31:29] = 001   // MAT task class
instWord[27:25] = bank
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

`func3[2:1] == 00` 进入原 MAT/GEMM 路径，`func3[2:1] == 01` 进入 conv 路径。`instWord[12]` 是族内模式位：在 MAT 路径表示 `mma`，在 conv 路径表示是否累加。

CSR 访问从旧版顺序编号切换为 `bank + subAddr`。host/testbench 不能继续使用旧 `csrIndex`，否则会把配置写入错误寄存器。GEMM 兼容路径的关键映射如下：

```text
problemM:         0 -> 3
problemN:         1 -> 7
problemK:         2 -> 0
strideA:          3 -> 8
strideB:          4 -> 12
strideC:          5 -> 13
A Swizzle MBS:    6 -> 15
B Swizzle MBS:    7 -> 16
C Swizzle MBS:    8 -> 17
Persistent Mode:  9 -> 9
Data Type:       10 -> 18
```

conv 路径复用同一个 MAT CSR bank，新增的 conv 语义 alias 包括：

```text
0..7    taskCi/taskWi/taskHi/taskWo/taskHo/taskWk/taskHk/taskCo
8..14   wiStride/hiStride/wkStride/hkStride/coStride/woStride/hoStride
15..17  input/kernel/output swizzle MBS
24..31  pad/dilation/stride related fields
```

## MatTaskGen数据流

`MatTop` 读取 CSR 中的尺寸、stride、dilation、padding、数据类型和 swizzle，构造统一的 `MatTask`。`MatTaskGen` 将任务展开成 A/B load、calc 和 C post-process command。GEMM 和 Conv 的 offset 0..7 均保存最后一个有效逻辑下标（尺寸减一），任务及四个子命令的 `taskHi/taskWi/taskCi/taskCo/taskHk/taskWk/taskHo/taskWo` 沿用同一编码，`taskCi` 的单位为逻辑元素。Conv 的八个尺寸直接传入；GEMM 使用 `taskWi=taskWo=M`、`taskCo=N`、`taskCi=K`，并设置 `taskHi=taskHk=taskWk=taskHo=0`。

20-bit 尺寸字段的 `0` 表示长度 1，`0xfffff` 表示长度 1,048,576，所有编码均表示非空维度，因此无需尺寸零值保护或非零断言。空任务必须由软件在编码前处理，不能将实际尺寸 0 减一写入 TCSR。stride、dilation、padding 和字节步长仍使用实际数值；Conv 的输入越界 padding mask 与 StrideDilation 一致性检查仍保留。局部需要元素数量时使用扩位 `last +& 1.U`，后续字节换算也需保留足够位宽。

默认 `cK=32` 时，16-bit 运算类每组覆盖 16 个逻辑 K 元素，8-bit 类覆盖 32 个，4-bit 类覆盖 128 个。TF16/TF32 的存储容器宽度独立决定每个操作数的读取字节数。循环边界直接使用末下标，地址与 stride 仍采用 URAM 字节地址位宽。

主要子模块职责如下：

```text
MatLoopGenerator           // 共用循环推进、地址步进和边界计算
MatAProducerTaskGen         // 生成 A/input tile load
MatBProducerTaskGen         // 生成 B/kernel tile load
MatConsumerTaskGen          // 生成 calc 命令并管理 tile 复用
MatPostProcessTaskGen       // 生成 C/output tile 写回命令
MatTaskGen                  // 汇总上述流程，对外提供统一 task generator 接口
```

地址展开、tile load、计算调度和写回调度分别验证。共用的 `DPALoadCmd`、`DPACalcCmd`、`DPAPostProcessCmd`、scale 描述和 producer 应答定义在 `MatTaskInterfaces.scala`。

## 统一后端连接

`MatTop` 仅实例化 `MatTaskGen`。其 `ldA/ldB/calc` 连接 `MatExec`，`pp` 连接 `MatPostProcess`；`ldA/ldB ack`、release 和 `ppAlloc` 直接返回相应子任务生成器。`MatPostProcess.finish` 用于指令计分板提交。

旧独立 GEMM 任务生成器及 `MatTaskRouteState` 已删除，后端不再根据指令类型切换任务所有者。

## RMW正确性修复

conv 路径会频繁使用 `clear=false` 的 C tile read-modify-write。典型 3x3 conv 中，同一个输出 C tile 会被多个 kernel tap 累加：第一个 tap 使用 `clear=true` 覆盖写 C，后续 tap 使用 `clear=false` 读取旧 C、累加当前 tap result、再写回 C。

旧实现只要 load queue 和 store queue 能接收，就会继续接受新的 RMW command。这样可能出现同一个 C 地址上，前一条 command 的 store 还没有真正写回 URAM，后一条 command 的 load 已经发出。后一条 load 读到 stale C，最终写回时会覆盖前一个 tap 的 partial sum。

修复位于 `MatPostProcess`：增加 pending store 地址表，记录已经被 PP 接收、但写响应尚未全部返回的 C tile store 地址。新的 `clear=false` command 进入前，会检查它的 C 地址是否命中 pending store：

```text
clear=true 覆盖写        -> 不需要等待
clear=false 地址不同     -> 可以继续流水
clear=false 地址相同     -> 等前一个 store 完成后再发起读取
```

这不是全局串行化 RMW，而是同地址 fence。它只阻塞会读到 stale C 的同地址快速回访场景；无关地址的 RMW 和 `clear=true` 覆盖写仍可继续流水。
### RMW 触发统计
#### 问题规模
| case | shape `(Hi,Wi,Ci,Hk,Wk,Co,Ho,Wo)` | output elems | C tile cmds per tap |
| --- | --- | ---: | ---: |
| `3x3_h1_w16_co16` | `(3,18,16,3,3,16,1,16)` | 256 | 2 |
| `3x3_h4_w32_co32` | `(6,34,16,3,3,32,4,32)` | 4096 | 32 |
| `3x3_h8_w32_co32` | `(10,34,16,3,3,32,8,32)` | 8192 | 64 |
| `3x3_h8_w64_co64` | `(10,66,16,3,3,64,8,64)` | 32768 | 256 |
| `1x1_h8_w64_ci64_co64` | `(8,64,64,1,1,64,8,64)` | 32768 | 256 |

#### 结果

| case | host result | PP cmd | clear | RMW | RMW conflict stall | pending full stall | cmd backpressure stall | max pending |
| --- | --- | ---: | ---: | ---: | ---: | ---: | ---: | ---: |
| `3x3_h1_w16_co16` | `matches=256 diffs=0` | 18 | 2 | 16 | 212 | 0 | 212 | 2 |
| `3x3_h4_w32_co32` | `matches=4096 diffs=0` | 288 | 32 | 256 | 0 | 0 | 2332 | 4 |
| `3x3_h8_w32_co32` | `matches=8192 diffs=0` | 576 | 64 | 512 | 0 | 0 | 4671 | 4 |
| `3x3_h8_w64_co64` | `matches=32768 diffs=0` | 2304 | 256 | 2048 | 0 | 0 | 24342 | 4 |
| `1x1_h8_w64_ci64_co64` | `matches=32768 diffs=0` | 256 | 256 | 0 | 0 | 0 | 2228 | 4 |

## Cosim覆盖

新的 cosim 覆盖在 `npu-kernels` 的 `conv-kernel` 分支中提供，核心文件为：

```text
kernel/kernel_bf16_conv2d.cpp
test_instructions/test_bf16_conv2d.cpp
include/npu_mat_csr.hpp
```

设备侧包含的测试 kernel 如下：

```text
bf16_conv2d_1x1_minimal           // Hi=1  Wi=16 Ci=16 Hk=1 Wk=1 Co=16 Ho=1 Wo=16
bf16_conv2d_1x1_ci32              // Hi=1  Wi=16 Ci=32 Hk=1 Wk=1 Co=16 Ho=1 Wo=16
bf16_conv2d_3x3_fulltile          // Hi=3  Wi=18 Ci=16 Hk=3 Wk=3 Co=16 Ho=1 Wo=16
bf16_conv2d_3x3_h4_w32_co32       // Hi=6  Wi=34 Ci=16 Hk=3 Wk=3 Co=32 Ho=4 Wo=32
bf16_conv2d_3x3_h8_w32_co32       // Hi=10 Wi=34 Ci=16 Hk=3 Wk=3 Co=32 Ho=8 Wo=32
bf16_conv2d_3x3_h8_w64_co64       // Hi=10 Wi=66 Ci=16 Hk=3 Wk=3 Co=64 Ho=8 Wo=64
bf16_conv2d_1x1_h8_w64_ci64_co64  // Hi=8  Wi=64 Ci=64 Hk=1 Wk=1 Co=64 Ho=8 Wo=64
```

host 侧 `test_bf16_conv2d` 支持 `identity`、`pattern`、`onehot` 和 `smoke` 模式。小 shape 用于定位 CSR、地址展开和输出布局问题；较大的 `h8/w64/co64` 级别 case 用于覆盖更接近真实使用的 tile 回访、RMW 累加和长周期 cosim 行为。

已作为当前回归参考的 cosim case 包括：

```text
3x3 pattern                         -> Summary: matches=256   diffs=0
3x3_h4_w32_co32 pattern             -> Summary: matches=4096  diffs=0
3x3_h8_w32_co32 pattern             -> Summary: matches=8192  diffs=0
1x1_h8_w64_ci64_co64 pattern        -> Summary: matches=32768 diffs=0
3x3_h8_w64_co64 pattern             -> Summary: matches=32768 diffs=0
```

长周期 cosim 建议关闭波形输出再运行，否则仿真时间会明显增加。`bf16_matmul` 仍应作为基础 sanity case 保留，用于确认非 conv MAT 路径没有被 conv 拓展破坏。
