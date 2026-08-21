# baseline 测试流程迁移到当前目录

本文说明如何把 `RVTNG-baseline` 中已经验证过的 co-sim / 三终端调试流程，迁移到当前目录 `RVTNG` 使用。

适用场景：

- 在当前仓库复用 baseline 的联合仿真流程
- 对当前仓库某个提交做 `qemu + host + gdb + RVTNG CLI` 联调
- 对比 baseline 与当前仓库行为差异

参考来源：

- baseline 文档：`/home/kruzz/workspace/RVTNG-baseline/THREE_TERMINAL_DEBUG_FLOW.md`
- baseline 仓库说明：`/home/kruzz/workspace/RVTNG-baseline/RVTNG/README.md`

## 路径映射

baseline 流程里的主要路径迁移到当前目录时，只需要替换 `RVTNG` 仓库路径，其它依赖路径通常不变。

| 组件 | baseline 路径 | 当前目录路径 |
|------|---------------|--------------|
| RVTNG 仓库 | `/home/kruzz/workspace/RVTNG-baseline/RVTNG` | `/home/kruzz/workspace/RVTNG` |
| npu-kernels | `/home/kruzz/workspace/npu-kernels` | 不变 |
| npu-qemu | `/workspace/npu-qemu` | `dependencies/npu-qemu` |
| npu-firmware | `/workspace/npu-firmware` | `dependencies/npu-firmware` |

## 迁移后的三终端流程

### 终端 A：启动 RVTNG 联合仿真器

如果是第一次运行，先拉取依赖：

```bash
cd /home/kruzz/workspace/RVTNG
make deps
```

创建目录:

```bash
mkdir /tmp/virtual_npu 
```


然后构建并启动：

```bash
cd /home/kruzz/workspace/RVTNG
make sim-run
```

也可以不经过 `make sim-run`，先构建再直接运行二进制：

```bash
cd /home/kruzz/workspace/RVTNG
make sim-build
sim/build/dayan_RVTNGTestTop
```

注意：

- `make sim-build` / `make sim-run` 会在缺少产物时自动构建 QEMU 和 firmware。
- QEMU 默认产物为 `dependencies/npu-qemu/build/dl-riscv64`。
- firmware 默认产物为 `dependencies/npu-firmware/bl0/bootrom.elf`。

看到下面这些输出后，说明仿真器已就绪：

- `Main: QEMU Ready!`
- `RVTNG CLI Shell`

### 终端 B：启动 host 测试程序

```bash
cd /home/kruzz/workspace/npu-kernels
./test_instructions/build/test_bf16_matmul
```

如果希望在运行前重编 host 测试，也可以用：

```bash
cd /home/kruzz/workspace/npu-kernels
make -C test_instructions build/test_bf16_matmul
./test_instructions/build/test_bf16_matmul
```

### 终端 C：GDB 连接 QEMU

```bash
cd /home/kruzz/workspace/npu-kernels
gdb-multiarch -q bin/kernels_pack.elf
```

GDB 中执行：

```gdb
target remote :1234
continue
```

### 回到终端 A：推进仿真

在 RVTNG CLI 中输入：

```text
n 10000
```

先做一个小步确认仿真真的在往前走。

如果需要确认波形正常生成：

```text
d
n 10000
```

然后检查 `wave/dayan_RVTNGTestTop.fst` 大小是否明显增长。

确认波形正常后，为了提速建议关闭波形再长跑：

```text
t
n 100000
n 100000
n 200000
```

通常 `400000+` 周期足够把 `test_bf16_matmul` 跑到结果阶段。

## 和 baseline 相比，当前目录需要注意的差异

### 1. 最重要的变化只有 RVTNG 路径

baseline 文档里写的是：

```bash
cd /home/kruzz/workspace/RVTNG-baseline/RVTNG
```

迁移到当前目录时，改成：

```bash
cd /home/kruzz/workspace/RVTNG
```

`npu-kernels` 路径通常不需要改。`npu-qemu` 和 `npu-firmware` 已迁移为当前仓库的 `dependencies/` 子模块路径。

### 2. 当前仓库 latest 不能直接复用 baseline 时代的 host CSR 定义

如果测试的是当前仓库较新的 `neomat` 提交，host 侧 `MAT` CSR offset 必须和当前 RTL 匹配。

已验证可用的 host 侧修复提交：

- `npu-kernels` 仓库提交：`f8e567b`
- 提交信息：`Fix neomat CSR offsets for latest RTL`

如果 host 侧还在用 baseline 时代的旧 CSR offset，latest 很容易在很早阶段触发断言，或者直接把矩阵参数喂错。

简化理解：

- 跑 baseline 对应老提交：可以用 baseline 时代的 host
- 跑当前仓库较新的 `neomat`：需要 host 侧 CSR offset 修正

### 3. worktree 或临时目录里可能缺少 `wave/`

在主仓库中通常已有 `wave/`，但如果你在临时 worktree 或 `/tmp/...` 目录测试，可能需要先手动创建：

```bash
mkdir -p wave
```

否则第一次导波形时可能拿不到有效的 `.fst` 文件。

### 4. `/tmp/virtual_npu` 挂载可能残留坏状态

如果 host 侧报：

- `Failed to initialize NPU device: -3`
- `Failed to initialize Runtime`

或者访问 `/tmp/virtual_npu` 时出现：

- `Transport endpoint is not connected`

说明上一次 FUSE 挂载残留了，需要先清理：

```bash
fusermount3 -uz /tmp/virtual_npu
```

然后再重新起一轮仿真。

也可能是没有创建该目录：

```bash
mkdir /tmp/virtual_npu 
```

### 5. 波形建议只在前期短开

在当前仓库里，带波形长跑会显著拖慢仿真。更推荐的流程是：

1. 先 `d`
2. 再 `n 10000`
3. 确认 `.fst` 文件变大
4. 用 `t` 关闭波形
5. 再长跑到 `400000+`

## 推荐的最小迁移命令集

如果只是把 baseline 三终端流程最小代价搬到当前目录，可以直接照下面做。

终端 A：

```bash
cd /home/kruzz/workspace/RVTNG
make deps
make sim-run
```

终端 B：

```bash
cd /home/kruzz/workspace/npu-kernels
./test_instructions/build/test_bf16_matmul
```

终端 C：

```bash
cd /home/kruzz/workspace/npu-kernels
gdb-multiarch -q bin/kernels_pack.elf
```

GDB 里：

```gdb
target remote :1234
continue
```

终端 A 中：

```text
n 10000
d
n 10000
t
n 100000
n 100000
n 200000
```

## 成功信号

正常情况下，host 侧应当看到：

- `Runtime initialized successfully.`
- `Kernel set loaded successfully.`
- `All Instr Test Finished.`

如果是正确结果，还应当：

- 不出现大面积 `Diff @...`
- 或者 `output.rpt` 与 `ref.rpt` 一致

## 常见问题

### 1. `Backend Init msg client Fail, retrying...`

通常是启动早期暂态，只要后面出现 `Main: QEMU Ready!` 就可以继续。

### 2. `:1234` 连接不上

先确认 QEMU 是否真的起来了：

```bash
ss -ltnp | grep 1234
```

### 3. host 直接初始化失败

优先检查：

1. `/tmp/virtual_npu` 是否已坏掉
2. 仿真器是否已经打印 `Main: QEMU Ready!`
3. GDB 是否已经 `target remote :1234` 并 `continue`

### 4. latest 很早就断言

优先检查 host 侧 `MAT` CSR offset 是否已经切到和当前 RTL 一致的版本。

## 清理

可以使用下面的顺序做一次干净清理：

```bash
pkill -f "Vdayan_RVTNGTestTop|QEMU_THREAD|gdb-multiarch|test_bf16_matmul" || true
fusermount3 -uz /tmp/virtual_npu || true
rm -f /tmp/card0_rvt_msg /tmp/card0_rvt_inst /dev/shm/uram_shm_0 /dev/shm/dram_shm_0
```
