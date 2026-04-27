# conv拓展修改内容

当前 RTL 侧改动主要位于 `src/main/scala/rvtng/neomat`，目标是在尽量不扰动原 GEMM/MM/MMA 路径的前提下，把 `conv2d/conv2da` 接入现有 MAT 后端。conv 与原 MAT 路径共享 `MatExec`、`MatPostProcess`、URAM load/store 和 PP slot 分配接口；新增逻辑集中在 conv task 展开、共享后端路由和 C tile RMW hazard 处理上。

## 协作分支

本次内部 GitLab 交付以以下分支 tip 为准，不再引用 GitHub 临时分支或中间调试提交。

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

`conv-extend` 中包含 RTL 侧 conv 扩展、共享后端路由以及 RMW hazard 修复；`conv-kernel` 中包含设备侧 conv kernel、host 侧 `test_bf16_conv2d` 测试入口，以及必要的 MAT conv CSR alias。协作者如果要复现 cosim，需要同时使用上述两个内部 GitLab 分支。

## 修改总览

conv 拓展包含四类核心变化：

- `MatTop` 解码扩展：识别 `conv2d/conv2da` task，并把它们路由到 `ConvTaskGen`。
- `ConvTaskGen` 数据流：根据 conv CSR 配置展开 input tile load、kernel tile load、calc command 和 output tile post-process command。
- 共享后端 owner 锁存：MAT 与 conv 共用后端时，task 生命周期内保持稳定路由，避免 ack/release/ppAlloc 回到错误 generator。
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

## ConvTaskGen数据流

conv 路径新增独立的 `ConvTaskGen`，把一条 `conv2d/conv2da` 指令展开成后端可执行的 load、calc 和 post-process command。它从 CSR 中读取输入尺寸、kernel 尺寸、stride、dilation、padding、数据类型、swizzle 和各类地址步长，再生成 A tile、B tile、计算命令和 C tile 写回命令。

主要子模块职责如下：

```text
ConvAddressGen              // 根据 Ho/Wo/Hk/Wk/Ci 等参数生成输入窗口地址
ConvAProducerTaskGen         // 生成 A/input tile load
ConvBProducerTaskGen         // 生成 B/kernel tile load
ConvConsumerTaskGen          // 生成 calc 命令并管理 tile 复用
ConvPostProcessTaskGen       // 生成 C/output tile 写回命令
ConvTaskGen                  // 汇总上述流程，对外提供统一 task generator 接口
```

这套拆分让地址展开、tile load、计算调度和写回调度可以分别验证，也避免把 conv 逻辑直接塞进原有 `MatTaskGen`。原 MAT/GEMM task generator 仍保留独立实现，conv 只在进入共享后端前与它竞争资源。

## 共享后端路由

`MatTop` 内部同时存在原有 `MatTaskGen` 和新增 `ConvTaskGen`。两者共享 `MatExec`、`MatPostProcess`、A/B load 通道、C read/write 通道和 PP slot 分配接口，所以共享接口不能只根据当前周期的 `instValid` 临时选择路由。

当前实现通过 `MatTaskRouteState` 记录 active task owner：

```text
activeTaskValid
ownerIsConv
```

当 `MatTaskGen` 发出 task 时，owner 记录为 MAT；当 `ConvTaskGen` 发出 task 时，owner 记录为 conv；直到 `MatPostProcess` 发出 finish，当前 task 才释放。active task 存在时，`routeConv` 由锁存 owner 决定；idle 且当前周期有新 instruction 时，才根据新 instruction 类型临时选择路由。

这个约束保证多拍返回的 `ldA/ldB ack`、`ldA/ldB release`、PP 反压和 finish 都回到发起该 task 的 generator，避免 conv task 执行中途被错误切回 MAT 路径。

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
