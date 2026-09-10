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
| MatTop / control | `MatControlStatusRegistersSpec`, `MatTopDecodeSpec`, `MatTopSetPtrSpec`, `MatTopScaleContextSpec`, `MatTopDataTypeSpec`, `MatTopMatCommandSpec` | `MatTopConvPackSpec`, `MatTopConvSpec` | — | `NeoMatTestSupport` |
| Exec / scale / postprocess | `MatExecScaleConnectSpec`, `MatMemIssueSpec`, `MatOperandPackerSpec`, `MatPostProcessFPAddSpec` | `MatExecPostProcessFramerSpec`, `MatPostProcessClearSpec`, `MatScaleRegistersSpec`, `MatTileRegistersSpec` | `MatExecBF16OneHotProbeSpec` | `MatExecBF16OneHotProbe`, `NeomatSramTestUtils` |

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
