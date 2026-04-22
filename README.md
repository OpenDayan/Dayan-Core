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

### 仿真用例编写说明

仿真用例编写在 npu-kernels 仓库中。仿真用例是一个类似 CUDA 的程序，不过更原始。用例分为 Host 部分和 Device 部分，Device 部分我们称之为 kernel，实现在 npu-kernels/kernel 目录下。

如 `test_macro_elementwise_kernel.cpp` 文件，是对向量对位指令的测试 kernel。

对于算子 Kernel，我们需要从主机侧编写主机程序，使用运行时对其进行调用。这部分程序实现在 npu-kernels/test_instructions 目录下，如 `test_instrs.cpp` 文件。

为了方便使用 vscode 对算子进行调试，我们需要为每个算子测试创建 vscode 调试任务，这部分实现在 `.vscode/tasks.json` 文件中，`inputs` 中有多个 `options` 可选择，可以将待测试的主机程序执行命令添加在这里。

在 vscode 中按下 F5 后，vscode 会由用户选择待测试程序，并在主机上启动待测试程序，之后启动 `gdb-multiarch` 连接到我们 RVTNG + QEMU 联合仿真平台上，对指令执行调试执行。

由于在 RVTNG 中启动 qemu 时，设置了等待调试器选项，所以如果不启动 gdb 连接 qemu 而直接启动测试程序，测试程序指令不会被 qemu 执行，张量指令也不会被正确发射。

### 波形查看

我们先前安装在服务器和本地的 surfer 工具，支持通过网络传输波形数据的 C/S 工作模式。我们使用这种机制来在本地查看服务器上的数据。RVTNG 启动后，可以使用命令 d 导出先前仿真部分的波形，并使用 surver 打开相应波形。

surver 打开波形后，会在机器的 4000 端口上启动一个服务。我们可以通过将该 4000 端口映射到本地，并使用本地 surfer 打开该端口上的服务来查看波形。

### surfer 插件

我们额外提供一套 surfer 插件，支持对 RVTNG 指令进行反汇编等操作 [rvt-plugin](https://git.rvnpu.cn/rvnpu/surfer-rvt-plugins)。

## 构建方式：
使用 `make UnitTest.mk` 构建单元测试 Makefile 文件

使用 `make -j all` 在 Verilator 中执行所有测试

## 查看波形

推荐使用 `surfer` 替代 `gtkwave` 作为波形查看器。

Surfer 采用服务端-客户端架构，可在服务端打开波形文件，并通过远程客户端网络访问服务端。

使用 Surfer 查看波形，在服务器集群上使用非常方便。

用户不再需要将波形下载到本地，再使用 gtkwave 打开这样的繁琐流程。

从这里获取 Surfer：[Surfer 官网](https://gitlab.com/surfer-project/surfer)

在服务器安装好 surver（Surfer 服务端） 并本地安装好 Surfer 后，建议配置 ssh 端口转发，以方便客户端访问服务器。

本项目 Makefile 中，已配置好查看波形的项目。这些项目以 surver_ 开头，如：

`make -j surver_FP8BF16FusedUnit`

运行该命令后，会自动生成待测硬件，并使用 Verilator 进行仿真生成波形，并使用 surver 打开波形提供服务。

surver 服务默认配置在 4000 端口，并使用 00000000 作为密钥。

在用户端（配置好端口转发后），可以使用 `surfer http://127.0.0.1:4000/00000000` 命令查看波形。

在使用 surfer 过程中，若波形存在更新，可以直接在 surfer gui 中使用刷新按钮更新，无需重启 surfer。
