RVT-New
=======================

新 RVT 指令集设计实现仓库，使用 Chisel 6.6.0。

## QEMU 联合仿真调试

本 RVT 指令实现仓库仅包含张量处理器，需要配合 RISC-V 标量处理器才能完成张量算子的测试执行。

本仓库提供一套集成的 QEMU 联合仿真调试机制，以下进行说明：

### 依赖准备

#### surfer/surver
集成环境依赖 surfer 这款跨平台的波形查看软件实现波形查看等相关功能。

用户需要先行安装 surfer 软件包中的 surver 服务端到执行仿真的机器，并在本地安装 surfer 客户端。

服务端及客户端可以在集群 public 目录下获取，或者通过官方 [Release 页面](https://gitlab.com/surfer-project/surfer/-/releases) 下载

#### npu-qemu
集成环境依赖 [npu-qemu](https://git.rvnpu.cn/rvnpu/npu-qemu) 仓库。用户需要克隆该仓库，并切换到 'rvtv2/dev' 分支自行编译。

编译命令：
```bash
mkdir -p build
pushd build
../configure --target-list=riscv64-softmmu
make -j$(nproc)
popd
```

*注意:* npu-qemu 仓库的路径在 RVTNG 仓库中进行了硬编码 (csrc/test/RVTNGTestTopTest.cpp: 142)，需要放置在 /workspace 目录下。用户可以通过软链接等方式满足这个要求，或者更改代码。

#### npu-firmware
集成环境依赖 [npu-firmware](https://git.rvnpu.cn/rvnpu/npu-firmware) 仓库。用户需要克隆该仓库，并切换到 'master' 分支自行编译。

编译命令：
```bash
cd bl0
make -j$(nproc)
cd -
```

#### npu-kernels
集成环境依赖 [npu-kernels](https://git.rvnpu.cn/rvnpu/npu-kernels) 仓库。

#### npu-runtime
npu-kernels 中的测试编译依赖 [npu-runtime](https://git.rvnpu.cn/rvnpu/npu-runtime) 仓库，用户需要克隆 npu-runtime 仓库，并将 npu-runtime 仓库与 npu-kernels 仓库置于同一目录下。

### 仿真运行说明

1. 安装上述依赖或者拉取依赖仓库
2. 在 RVTNG 仓库中，使用命令 `make -j`nproc` wave/RVTNGTestTop.fst` 构建并运行联合仿真器或者使用命令 `make run_RVTNGTestTop` 来运行上次构建的联合仿真器
3. 使用 vscode 打开 npu-kernels 仓库
4. 在 vscode 中确保已安装 Native Debug 插件
5. 在 vscode 中按下 F5，选择希望执行的测试，并确认开始调试
6. 等待 vscode 中跳出调试浮窗，选择继续执行（绿色播放键）
7. 在 RVTNG 的联合仿真器 CLI 界面中，输入 `n` 或者其它命令控制仿真进度或者控制波形输出（可以使用 help 命令查看帮助信息）

### 历史仿真用例编写说明（过时）

> 注意：本节描述的 `csrc/test/*.cpp` / `npu-kernels` / QEMU 联合仿真测试链路属于历史模式，当前仅用于部分系统级联调与回归兼容，正在逐步淘汰。新增单元测试请优先使用下文的 `ScalaTest + ChiselSim` 模式。

历史模式下，仿真用例编写在 `npu-kernels` 仓库中。仿真用例是一个类似 CUDA 的程序，不过更原始。用例分为 Host 部分和 Device 部分，Device 部分我们称之为 kernel，实现在 `npu-kernels/kernel` 目录下。

如 `test_macro_elementwise_kernel.cpp` 文件，是对向量对位指令的测试 kernel。

对于算子 kernel，我们需要从主机侧编写主机程序，使用运行时对其进行调用。这部分程序实现在 `npu-kernels/test_instructions` 目录下，如 `test_instrs.cpp` 文件。

为了方便使用 vscode 对算子进行调试，我们需要为每个算子测试创建 vscode 调试任务，这部分实现在 `.vscode/tasks.json` 文件中，`inputs` 中有多个 `options` 可选择，可以将待测试的主机程序执行命令添加在这里。

在 vscode 中按下 F5 后，vscode 会由用户选择待测试程序，并在主机上启动待测试程序，之后启动 `gdb-multiarch` 连接到 RVTNG + QEMU 联合仿真平台上，对指令执行进行调试。

由于在 RVTNG 中启动 qemu 时设置了等待调试器选项，如果不启动 gdb 连接 qemu 而直接启动测试程序，测试程序指令不会被 qemu 执行，张量指令也不会被正确发射。

### 历史模式波形查看

对于上述历史联合仿真模式，RVTNG 启动后可以在 CLI 中输入 `d` 导出先前仿真部分的波形，并使用 `surver` 打开相应波形。

`surver` 打开波形后，会在机器的 `4000` 端口上启动一个服务。我们可以通过将该端口映射到本地，并使用本地 `surfer` 连接该服务来查看波形。

### surfer 插件

我们额外提供一套 surfer 插件，支持对 RVTNG 指令进行反汇编等操作 [rvt-plugin](https://git.rvnpu.cn/rvnpu/surfer-rvt-plugins)。

## 推荐测试方式

新增硬件单元测试请优先使用 `src/test/scala` 下的 `ScalaTest + ChiselSim` 模式。这是 Chisel 官方当前主推的仿真测试方式，也会直接将测试输出组织到 `build/chiselsim/` 目录下，便于定位日志与波形。

一个最小测试骨架如下：

```scala
import chisel3.simulator.scalatest.ChiselSim
import org.scalatest.flatspec.AnyFlatSpec

class PartialURAMSpec extends AnyFlatSpec with ChiselSim {
  behavior of "PartialURAMHarness"

  it should "..." in {
    simulate(new PartialURAMHarness) { dut =>
      // poke / expect / step
    }
  }
}
```

更完整的 `ChiselSim` API、`simulate` / `simulateRaw`、目录结构、以及 `-DemitVcd=1` 等命令行参数说明，请参考 Chisel 官方文档：

- [Testing | Chisel](https://www.chisel-lang.org/docs/explanations/testing)

## 构建与测试

- `make UnitTest.mk`
  生成仓库内已有 Verilator 目标的 Makefile。
- `make -j all`
  执行 `UnitTest.mk` 中的默认目标。
- `make testonly <ScalaTest pattern>`
  运行指定的 `ScalaTest + ChiselSim` 测试。
  例如：`make testonly rvtng.neouram.PartialURAMSpec`
- `make testwave <ScalaTest pattern>`
  运行指定测试，并透传 `-DemitVcd=1` 导出 VCD 波形。
  例如：`make testwave rvtng.neouram.PartialURAMSpec`

上述两个测试目标分别等价于：

- `./mill test.testOnly <pattern>`
- `./mill test.testOnly <pattern> -- -DemitVcd=1`

## 查看波形

推荐使用 `surfer` / `surver` 查看波形。

对于 `ScalaTest + ChiselSim` 测试，当启用 `-DemitVcd=1` 后，波形默认位于：

`build/chiselsim/<Spec>/<Scope>/<Case>/workdir-verilator/trace.vcd`

本仓库提供了辅助脚本 `scripts/chiselsim_wave.py`，并通过 Makefile 暴露为 `make surver`：

- `make surver`
  扫描并列出当前 `build/chiselsim` 下可用的 `trace.vcd`。
- `make surver <关键字>`
  按 `Spec` / `Scope` / `Case` 关键字匹配并打开波形。
  例如：`make surver PartialURAMSpec`
- `make surver <编号>`
  按列表编号打开波形。

脚本最终会执行：

`surver <trace.vcd> --port 4000 --token 00000000`

在用户端（配置好端口转发后），可以使用：

`surfer http://127.0.0.1:4000/00000000`

对于历史的模块级 `wave/*.fst` 目标，仓库中原有的 `surver_<Module>` Makefile 目标仍可继续使用。
