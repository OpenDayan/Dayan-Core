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
集成环境依赖 [npu-qemu](https://git.rvnpu.cn/rvnpu/npu-qemu) 仓库。默认路径为 `dependencies/npu-qemu`，可以通过 `make deps` 拉取。

编译命令：
```bash
make qemu
```

当 `dependencies/npu-qemu/build/dl-riscv64` 不存在时，`make sim-build` / `make sim-run` 会自动构建 QEMU。

#### npu-firmware
集成环境依赖 [npu-firmware](https://git.rvnpu.cn/rvnpu/npu-firmware) 仓库。默认路径为 `dependencies/npu-firmware`，可以通过 `make deps` 拉取。

编译命令：
```bash
make firmware
```

当 `dependencies/npu-firmware/bl0/bootrom.elf` 不存在时，`make sim-build` / `make sim-run` 会自动构建 firmware。

#### npu-kernels
集成环境依赖 [npu-kernels](https://git.rvnpu.cn/rvnpu/npu-kernels) 仓库。

#### npu-runtime
npu-kernels 中的测试编译依赖 [npu-runtime](https://git.rvnpu.cn/rvnpu/npu-runtime) 仓库，用户需要克隆 npu-runtime 仓库，并将 npu-runtime 仓库与 npu-kernels 仓库置于同一目录下。

### 仿真运行说明

1. 安装上述依赖或者拉取依赖仓库
2. 在 RVTNG 仓库中，使用命令 `make sim-run` 构建并运行联合仿真器
3. 使用 vscode 打开 npu-kernels 仓库
4. 在 vscode 中确保已安装 Native Debug 插件
5. 在 vscode 中按下 F5，选择希望执行的测试，并确认开始调试
6. 等待 vscode 中跳出调试浮窗，选择继续执行（绿色播放键）
7. 在 RVTNG 的联合仿真器 CLI 界面中，输入 `n` 或者其它命令控制仿真进度或者控制波形输出（可以使用 help 命令查看帮助信息）

### 联合仿真波形查看

RVTNG 启动后可以在 CLI 中输入 `d` 导出先前仿真部分的波形，并使用 `surver` 打开相应波形。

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

- `make sim-build`
  构建当前 CMake 联合仿真器，必要时自动构建 QEMU 和 firmware。
- `make sim-run`
  构建并运行当前 CMake 联合仿真器。
- `make testonly <ScalaTest pattern>`
  运行指定的 `ScalaTest + ChiselSim` 测试。
  例如：`make testonly rvtng.neouram.PartialURAMSpec`
- `make testwave <ScalaTest pattern>`
  运行指定测试，并透传 `-DemitVcd=1` 导出 VCD 波形。
  例如：`make testwave rvtng.neouram.PartialURAMSpec`

上述两个测试目标分别等价于：

- `./mill test.testOnly <pattern>`
- `./mill test.testOnly <pattern> -- -DemitVcd=1`

### FlexVec 吞吐测试

以下命令均在 RVTNG 仓库根目录执行。只编译测试代码：

```bash
./mill --no-server test.compile
```

运行完整的 FlexVec 算子吞吐测试：

```bash
./mill --no-server test.testOnly rvtng.flexvec.VecGroupOperatorThroughputSpec
```

只运行 eight-row Attention 的 D=128/256 吞吐测试：

```bash
./mill --no-server test.testOnly rvtng.flexvec.VecGroupOperatorThroughputSpec -- \
  -z 'sustain eight-row D=128/256 attention throughput'
```

Attention 测试使用一个 VecGroup、8 个并行 thread 和 32 个 eight-row task。输出同时汇报 `IPC/group` 和 `Scores/(Cycle*Group)`：

```text
IPC/Group = 已发射指令数 / 总周期数
Scores/(Cycle*Group) = task 数 * 8 rows * D / 总周期数
```

当前回归门槛为 `IPC/Group >= 0.65` 且 `Scores/(Cycle*Group) >= 2.7`。首次运行需要编译 Verilator 模型，耗时会明显长于后续的 Scala 增量编译。上述命令使用默认 SFU 配置，不包含 `sfuRatio=4` 变体。Attention 的工作负载、调度事件和性能基线见 [Attention 算子实现说明](Docs/09-FlexVec/Attention算子实现说明.md)。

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
