# NeoMat Chisel 测试维护

这个目录使用文件级 metadata 记录每个 NeoMat Chisel 测试的维护角色和覆盖边界。
metadata 中的 tier 不是运行时测试阶段；所有可执行 Spec 仍由同一个 ChiselTest 流程发现和运行。

## 分层

- `General`：当前 NeoMat 规格的可执行契约。
- `Regression`：对 bug、竞态或脆弱集成路径的窄范围复现；除非合并进更完整的场景，否则不继续膨胀。
- `General with regression capsules`：主要覆盖当前规格，同时保留少量具名保护用例。
- `Support harness`：共享 driver、probe、encoder 或 elaboration 隔离设施；自身不承载测试断言。

## 当前清单

| 区域 | General | General with regression capsules | Regression | Support harness |
| --- | --- | --- | --- | --- |
| Conv taskgen | `ConvAddressGenSpec`, `ConvConsumerTaskGenSpec`, `ConvPostProcessTaskGenSpec` | `ConvAProducerTaskGenSpec`, `ConvBProducerTaskGenSpec`, `ConvATileLoadSpec`, `ConvBTileLoadSpec`, `ConvTaskGenSpec` | `ConvTaskGenRealFlowSpec`, `ConvTileLoadWithMemIssueSpec`, `ConvWritebackIntegrationSpec` | |
| MatTop / control | `MatControlStatusRegistersSpec`, `MatTopDecodeSpec`, `MatTopSetPtrSpec`, `MatTopScaleContextSpec`, `MatTopDataTypeSpec`, `MatTopMatCommandSpec` | `MatTopConvPackSpec`, `MatTopConvSpec` | | `NeoMatTestSupport` |
| Exec / scale / postprocess | `MatExecScaleConnectSpec`, `MatMemIssueSpec`, `MatOperandPackerSpec`, `MatPostProcessFPAddSpec` | `MatExecPostProcessFramerSpec`, `MatPostProcessClearSpec`, `MatScaleRegistersSpec`, `MatTileRegistersSpec` | `MatExecBF16OneHotProbeSpec` | `MatExecBF16OneHotProbe`, `NeomatSramTestUtils` |

参数 General 套件：`MatParametersSpec`。

## 参数测试

完整阵列及执行后端测试使用 `MatParams`；独立命令生成器、窄地址和小 K
叶子测试使用 `MatTaskParams`，并显式传入 `MatOperandParams`、`MatScaleParams`
或 `MatResultParams`。独立 PostProcess 算术测试也可使用局部形状加 result 配置；C 行宽必须等于 URAM word 宽。General 套件 `MatParametersSpec` 覆盖 cN=8 的三种 M 规模资源快照、
非法完整配置即时拒绝、URAM 地址位宽派生及局部测试配置；旧
`MatPayloadGeometrySpec` 已合入该套件。

`MatExecPostProcessFramerSpec` 的驻留容量为 `sK=8`，计算序列仍覆盖 K1–K5
及所有非零 C slot mask。驻留容量须符合二次幂寻址约束，不能用计算轮数代替。
`MatPostProcessFPAddSpec` 保留两列局部算术配置；`MatTopConvPackSpec` 只实例化
CSR 和 taskgen，也使用局部配置，不要求满足完整 DPArray 的形状限制。

## Elaboration 隔离

当前 MBIST/SRAM 集成会在 XS-Utils 中维护进程级 registry。Mill 在同一个 JVM 中连续 elaboration 多个 DUT 时，残留节点可能串入下一个测试。

- 可执行 Spec 统一混入 `rvtng.IsolatedChiselSim`。
- `IsolatedChiselSim` 在每次 `simulate` 前后清理 process-global elaboration state。
- 同一测试内多次调用 `simulate` 时无需额外清理；`resetSramElaborationState()` 仅为旧测试保留兼容入口。
- 当前测试不在同一 JVM 内并行 elaboration；不要在 Spec 中启用 `ParallelTestExecution`。
- SRAM/MBIST registry 的反射访问只保留在 `NeomatSramTestUtils`，不要复制到各个 Spec。

## 当前审核记录

- GEMM 与卷积均走 `ConvTaskGen`。旧 Mat consumer、post-process generator 和 task-owner 路由的专用测试随旧模块删除；C-slot 尾块与 cohort 由 `ConvConsumerTaskGenSpec`、`ConvPostProcessTaskGenSpec` 维护，GEMM 命令映射由 `MatTopMatCommandSpec` 维护。
- MXFP8 scale 在 `MatExec` 延迟到 DPArray 的 Stage-4 接口；`MatExecScaleConnectSpec` 和 DPUnit 测试必须按 Stage-4 契约驱动/观察 scale。
- `MatScaleRegistersSpec` 维护 slot admission、物理 slot 隔离/复用、padding 和 MXFP4 group 等一般契约。
- `MatTopDecodeSpec` 的 probe 会镜像 decode 方程，只用于公开 encoding 契约；真实 MAT command packing 由 `MatTopMatCommandSpec` 保护。
- 原 `MatTopConvCommandSpec` 已吸收到 `MatTopConvSpec`。新覆盖优先进入真实 `MatTop` 路径，不再增加平行 decode probe。
- `ConvATileLoadSpec` 与 `ConvBTileLoadSpec` 重复较多 one-hot harness 逻辑；后续修改应抽取共享 tile-load support。
- 原 `MatExecScaleAckSpec` 已吸收到 `MatExecScaleConnectSpec`；scale admission、乱序 completion、owner remap 和 reset 后复用共享一次 elaboration。
- 临时的 `MatExecReductionProbe` 和 `MatExecPostProcessPairProbe` 已删除；cohort/PP owner 边界由 `MatExecPostProcessFramerSpec` 维护。

新增或拆分测试文件时，应同时更新文件头 metadata 和本清单；修改流水层次或共享 helper 契约时，还应更新对应 `Covers`/`Notes`，避免 metadata 再次变成旧拓扑的描述。


## 配置吞吐

`MatRegV1ThroughputChiselSimSpec`（16×8）和 `Mat4x8ThroughputChiselSimSpec` 共用 `MatShapeThroughputChiselSimSpec`，均覆盖
10 个 case：BF16/FP8/FP4/SINT4 的 GEMM 与 Conv，以及 MXFP8/MXFP4 GEMM。
任务按物理阵列方向裁剪，保留相同输出 tile 数和理论 Calc 周期：

| 阵列 | GEMM M/N | Conv Ho/Wo/Co | Conv Hi/Wi |
| --- | --- | --- | --- |
| 16×8 | 64/128 | 8/32/32 | 10/34 |
| 4×8 | 16/128 | 8/8/32 | 10/10 |

Conv 均为 3×3、stride 1、无 padding。BF16 K/Ci128，FP8/MXFP8 256，4bit 512。
默认每个 case 独立复位，仅执行一条 MAT，无预热；测量窗口断言一次任务 admission。
`RVTNG_MATREG_WARMUP_TASKS=2` 可复现旧 kernel 的两次窗口外预热，
测量窗口仍然只有一条 MAT。日志显式记录 `warmup_tasks`，不可混作冷启动结果。

`RVTNG_MATREG_CASES` 可筛选 case。`RVTNG_MATREG_SWIZZLE_PROFILE=shape|kernels|zero`
选择地址布局，默认 `shape`；`kernels` 逐项迁移 npu-kernels `489fb3acd06f` 的
`include/neomat_matreg_swizzle.hpp`，A/B/C 均按 case 设置。
`legacy` 是 `kernels` 的别名。16×8 的 `shape` 使用这组 kernel 配置。
早期迁移提交 `cc72347` 误用了 `df6add83dde0` 的 A/B=0 默认值，
其 16×8 结果不能当作 `041e46b / 489fb3a` 优化基线的复现。
小阵列默认值经过 665 组 RTL 候选测量，按完整任务周期、Calc span 顺序选优；
BF16/FP8 共用布局，FP4/SINT4 共用布局，MX 格式分别选择。最佳限于本次候选范围，
并且依赖上述任务尺寸。参数保存在共用 spec 的 `measuredSwizzles` 表中。
扫描时可用 `RVTNG_MATREG_SWIZZLE_PLAN=/absolute/plan.csv`，每行
`shape,case,variant,a,b,c`，a/b/c 为十六进制 MBS，注释行以 `#` 开头。
各候选复用已编译 RTL，并按 `RVTNG_CHISELSIM_JOBS` 限制独立仿真的并行度。

结果行包含任务尺寸、swizzle、逻辑运算量、理论及实际 Calc 数、OPS/cycle 和
六个 URAM channel 的请求数。周期直接按 Calc `valid && ready` 采样：
`startup` 从 MAT 指令握手至首个 Calc 前；`span` 为首末 Calc 间的含端点周期；
`drain` 为最后 Calc 后至 barrier 返回，包含写回和完成协议。
`total = startup + span + drain`，`attainment = theoretical_calc / span × 100%`。
理论 Calc 包含在 span 内，不重复加入 total。另断言 DPA 活跃数相同且固定延迟两拍。
这组测试使用未初始化为数值样本的 SRAM，仅验证控制时序和吞吐，数值正确性由
独立执行/访存测试覆盖。不同 profile 的结果不能混用。
