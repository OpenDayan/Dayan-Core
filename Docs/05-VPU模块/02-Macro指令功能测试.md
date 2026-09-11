# Macro 指令功能测试与实现对照

`NeoVecInstructionFunctionalSpec` 使用 `ParallelChiselSim` 编译一次完整的
`NeoVecTop`，并为每个指令程序启动独立的仿真进程。所有测试真值都在 Scala 中生成；
仿真不调用、不链接、不读取 rvtng-cmodel 的结果。

测试文件：

- [NeoVecInstructionFunctionalSpec.scala](../../src/test/scala/rvtng/neovec/NeoVecInstructionFunctionalSpec.scala)：缓存编译、并行运行、失败汇总。
- [NeoVecMacroCases.scala](../../src/test/scala/rvtng/neovec/NeoVecMacroCases.scala)：指令覆盖矩阵和 Scala 数值真值。
- [NeoVecTestProgram.scala](../../src/test/scala/rvtng/neovec/NeoVecTestProgram.scala)：指令编码、TCSR 程序、URAM 模型、完成检查、真值导出。
- [compare_neovec_cmodel.py](../../scripts/compare_neovec_cmodel.py)：独立运行的离线 cmodel 对照脚本。

## 运行

从 RVTNG 根目录运行 RTL 测试，不需要 cmodel checkout：

```sh
RVTNG_CHISELSIM_JOBS=12 ./mill -i test.testOnly rvtng.neovec.NeoVecInstructionFunctionalSpec
```

按场景名筛选，例如只验证 FP32 乘法：

```sh
RVTNG_CHISELSIM_JOBS=3 RVTNG_MACRO_FUNCTIONAL_FILTER=elemwise.vv.mul.fp32 \
  ./mill -i test.testOnly rvtng.neovec.NeoVecInstructionFunctionalSpec
```

默认运行 319 个已有执行通路的场景。若同时审计解码接受但没有对应算术通路的格式，运行全部 393 个场景：

```sh
RVTNG_CHISELSIM_JOBS=12 RVTNG_MACRO_INCLUDE_DECODE_ONLY=1 \
  ./mill -i test.testOnly rvtng.neovec.NeoVecInstructionFunctionalSpec
```

默认输出位于 `build/neovec-functional/supported/`，393 个场景的完整审计位于
`build/neovec-functional/all/`，筛选运行则位于
`build/neovec-functional/<filter>/`：

- `results.csv`：逐场景的 `rtl_support`、PASS/FAIL、实际值和期望值。
- `vectors/<scenario>/input.bin`：输入内存和完整指令程序。
- `vectors/<scenario>/expected.tsv`：Scala 生成的地址、字节数、期望位模式和容差。
- `simulator-error.txt`：若 RTL assertion 导致仿真进程退出，保存 ChiselSim 提取的错误日志位置。

每个场景的执行脚本和仿真日志另外保存在 `build/chiselsim/NeoVecInstructionFunctionalSpec/`。
即使某个场景失败，仍会完成其余场景并写出汇总；最后通过 ScalaTest assertion 报告失败。
测试没有把已知错误改成通过、忽略或 pending。

可在 RTL 测试结束后，单独对照 cmodel：

```sh
python3 scripts/compare_neovec_cmodel.py \
  --vectors build/neovec-functional/supported \
  --cmodel ~/rvtng-cmodel --jobs 12 --strict
```

脚本编译 checkout 中真实的 `rvt64/rvt64.cpp`，将 Scala 导出的同一份指令和输入交给
cmodel 执行，再与导出的 Scala 真值比较。它不生成算术真值，也不会回写 Scala 真值。
默认模式只生成审计结果；`--strict` 使已实现操作的差异返回非零退出码。
cmodel 运行错误在两种模式下都返回非零退出码。
对照全部 393 个场景时，将 `--vectors` 改为 `build/neovec-functional/all`。

对照结果位于 `cmodel-offline/results.csv`；`provenance.json` 记录 checkout 路径、HEAD、
工作区状态、实际 C++ 源文件/头文件 SHA-256 和编译命令。每个场景都实际执行，
`UNSUPPORTED` 表示已审阅的 cmodel 未实现组合没有产生所需结果，不代表跳过运行。

## 覆盖范围

基准配置是 `VecParams()`：32 B 向量、8 个 32-bit lane、4 个规约生成器、
16 个物理 TCSR bank、SFU 复用比例 8。

| 类别 | 指令/格式 | 场景数 |
|---|---|---:|
| Elementwise | add/sub/mul/max/min × FP32/S32/U32 × vv/sv/iv | 135 |
| Convert | 下表中的 15 个转换对 | 73 |
| SFU | log2/exp2/sin/cos/rsqrt/recip/tanh/sqrt，按手册字段位置编码 | 24 |
| Reduce | add/max/min × FP32/S32/U32，max/min 有/无索引，基地址对齐/偏移 4 B | 150 |
| 地址 | 不同输入/输出 Swizzle、转换双输出、四维索引目标步长/Swizzle、非对齐写回 | 9 |
| 连续程序 | add→mul 数据依赖、执行期间修改 TCSR 与 group 7 隔离 | 2 |
| 合计 | | 393 |

393 个场景包含 **319 个已有执行通路的场景**，另有 **74 个仅解码接受的能力缺口探测**。
后者在 CSV 中标为 `decode-only`：S32/U32 elementwise add/sub/mul，以及 S32/U32 reduce add。
当前这些请求最终进入 FP32 算术单元。`implemented` 表示存在相应执行通路，不能解释为已经验证正确。

| 源格式 | 目标格式 |
|---|---|
| S32 | FP32、S16 |
| FP32 | S32、BF16、FP16 |
| BF16 | FP32、MXFP8E4M3 |
| FP16 | FP32 |
| S16 | S32、S8 |
| S8 | S16、BF16 |
| U8 | BF16 |
| S4、U4 | FP8E4M3 |

Elementwise/SFU 包含单元素、整拍、19 元素尾拍及四维非紧凑步长。
常规转换在输入工作块的 `1 / B-1 / B / B+1 / 2B+3` 长度上测试，覆盖扩宽、缩窄、
双加载、双写回、低/高半字和半字节顺序。MXFP8 测试完整 K32 块，使用不同块的不同 scale，
覆盖 32/64/96 元素与逐字节 scale 写回。规约长度为 1/7/8/9/33，外层有 6 行，
覆盖 4 个生成器之后的不完整批次。地址专项还覆盖 FP32 输出偏移 4/16/28 B、
FP16 输出偏移 2/30 B，以及源/目标 Swizzle 不同的四维规约索引。

URAM 驱动分别延迟两个加载通道和写回通道，写回通道周期性阻塞 21 拍，响应延迟为 2～10 拍。
检查 byte-enable、输出区域外写入、遗漏写入、结果值，以及最后一笔 store acknowledgement
之后才允许 BAR 返回；所有输入、间隙和保护区域都有非零初值。

未纳入正向执行覆盖的手册条目：

- `shuffle.benes`：中文手册明确标为实验性、暂不实现；NeoVec 没有对应执行通路。
- `shuffle.compress`：中文手册有定义，但 NeoVec 和当前 cmodel 都没有执行分支。
- 简介提到的 ACT 没有独立的指令编码条目；已实现的 tanh 等函数按 SFU 覆盖。
- RTL 保留的 Pool 分支没有当前手册中的对应 MACRO 指令条目，因此不视作本轮 ISA 覆盖项。

本测试是指令/格式及边界行为覆盖，不是 RTL line/toggle coverage；不声称覆盖所有参数化宽度、
所有浮点位模式、所有错误中断或未定义编码。

## Scala 真值约定

整数使用 `BigInt` 计算和显式位宽截断；整数缩窄按照当前转换单元的有符号饱和约定。
FP32 基本运算使用 JVM Float。BF16/FP16 的舍入由 Scala 根据目标指数、精度与量化步长计算，
包括 nearest-even、次正规数、零、无穷大和 NaN；不调用 RTL 转换辅助函数。
FP8 用可表示值集合求最近值；MXFP8 场景使用数学上已知的块尺度及截断约定。

规约使用小整数或可精确表示的浮点整数，避免加法树顺序影响比较；索引使用唯一极值，
避免给手册未规定的相等值索引选择强加规则。SFU 使用 Scala `math` 的解析函数，
容差为 `2e-4 * max(1, abs(expected))`，同时要求实际值有限。SFU 特殊值的异常语义不在此次数值覆盖内。

手册没有规定完整转换细节，因此 RNE、饱和和 NaN payload 保留等测试是对当前 RTL
转换约定的验证；cmodel 的相关差异归类为实现差异，不全部归因于违反手册。
中文手册规定 SFU 编号 0～5；tanh/sqrt 的编号 6/7 取自当前 RTL。所有 SFU 场景的
Operation 均编码于手册指定的 `[39:32]`。原先额外诊断旧实现编码 `[45:40]` 的 24 个
重复场景已移除，该位置属于保留字段，不再作为正向指令编码。

## 2026-09-11 修复与实测结果

核对的手册版本是 `b8c73f147df0b7e6f87be0641dac64abd130d484`。
本次修复基于 RVTNG `2c2c45b` 和 cmodel `831e3505c87d119813d28e8a5ad1b5e615b80401`，
结果对应两个 checkout 中的工作区修复，实际编译源码哈希记录于离线报告的 `provenance.json`。

下表统计默认的 **319 个受支持格式场景**，不混入仅解码接受的 74 个能力缺口探测：

| 类别 | RTL 通过 | RTL 失败 | cmodel 一致 | cmodel 差异 | cmodel 未实现 |
|---|---:|---:|---:|---:|---:|
| Elementwise | 81 | 0 | 45 | 0 | 36 |
| Convert | 73 | 0 | 15 | 0 | 58 |
| SFU | 24 | 0 | 18 | 0 | 6 |
| Reduce | 130 | 0 | 90 | 0 | 40 |
| 地址 | 9 | 0 | 8 | 0 | 1 |
| 连续程序 | 2 | 0 | 2 | 0 | 0 |
| 合计 | **319** | **0** | **178** | **0** | **141** |

完整默认 ScalaTest 和离线 `--strict` 命令均通过。cmodel 的 `UNSUPPORTED` 仍实际执行，
表示已记录的未实现指令/格式组合；这些组合没有被补成软件模拟真值或用于判断 RTL 正确性。

本次修复对应关系：

| 问题 | 回归过滤器 | 修复 |
|---|---|---|
| `iv` 标量受外层步长影响 | `elemwise.iv` | `VecElemCtrl` 在数据广播模式直接使用锁存的 `baseA` 标量，所有维度保持同一 GPR 值。 |
| U32 min/max 操作码被截断 | `elemwise.vv.max.u32`、`reduce.max.u32` | `VecMaxMinUnit` 的操作码和控制流水扩展至 3 bit。 |
| S32 min/max 异号比较错误 | `elemwise.vv.max.s32`、`reduce.min.s32` | 比较器按完整 32-bit 有符号整数比较，保持原有相等值选择行为。 |
| SFU 字段位置不一致 | `sfu.manual` | RTL 和 cmodel 均从 `[39:32]` 获取 Operation。 |
| MXFP8 第二个 scale 断言 | `convert.mxfp8e4m3.bf16.n64`、`.n96` | C/E 写口各自用所属请求的尺寸检查边界，只在该口实际写入时断言。 |
| 转换第二路输出 Swizzle 错误 | `address.swizzle.convert-dual-output` | 连续 E 输出使用 `DstSwizzleMBS`。MXFP8 独立 scale 张量仍使用 Src1 配置。 |
| 规约索引步长错误 | `address.reduce-index-destination-strides`、`address.swizzle.reduce-index-4d` | RTL 和 cmodel 的索引写入均使用 Dst 的三维步长和 Swizzle；cmodel 索引地址校验同步使用 Dst。 |
| 非对齐逐元素写回数据错位 | `address.elemwise-offset`、`address.convert-fp16-offset` | `VecStu` 按字节偏移同步移动数据和 byte-enable，保护区域不得被修改。 |
| cmodel 拒绝合法偏移写回 | `reduce.max.fp32.index.n9.offset4`、`address.convert-fp16-offset2` | 写回按元素宽度检查对齐；读取仍要求 32 B 对齐，同时检查实际使用的外层步长。 |
| cmodel 未应用 Swizzle | `address.swizzle` | URAM helper 在维度地址计算后应用对应操作数的 Swizzle。 |
| cmodel 转换约定不同 | `convert.s32.fp32`、`convert.bf16.fp32`、`convert.fp16.fp32` | MACRO FP32 转换复用位级 `vec_convert.hpp`：RNE、整数饱和、无穷/NaN/次正规处理与 Scala/RTL 一致，加载/写入使用 `memcpy` 保留原始位模式。 |

还运行了以下现有 RTL 套件，共 12 个测试全部通过：
`VecCtrlBroadcastSpec`、`VecLduBroadcastSpec`、`VecCVTGroupSpec`、`MacroMulExecutionSpec`、
`VecCreditFIFOSpec`、`LoopGeneratorHarnessSpec`、`NeoVecDecodeErrorSpec`。

cmodel 的 `vec_convert_test`、`resource_integration_test` 和新增的
`macro_address_validation_test` 均通过。新增地址校验测试验证合法元素偏移、非法加载/写回对齐、
三个外层维度的步长、未使用维度、GPR 标量免除 URAM 地址检查、规约索引目标步长及上下文越界。
在 cmodel 根目录可单独运行：

```sh
make -C tests ../build/tests/macro_address_validation_test
./build/tests/macro_address_validation_test
```

整数 add/sub/mul 的 74 个 `decode-only` 场景仍用于探测既有能力缺口：NeoVec 的相应请求
目前进入 FP32 运算器。本次没有新增这些整数执行通路。非 32 B 对齐的 RTL 写回请求仍须
落在单个 32 B 物理端口内；跨拍非对齐向量请求继续受 `VecStu` 现有边界断言约束。

逐场景结果见当前运行生成的 `results.csv` 与 `cmodel-offline/results.csv`。
