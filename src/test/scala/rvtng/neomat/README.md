# NeoMat Chisel 测试维护

这个目录通过文件级元数据来保持 NeoMat Chisel 测试在 RTL 规格演进时仍然容易阅读。
元数据里的 tier 只是维护信号，不是运行时测试阶段；所有 Chisel 测试仍然可以一起运行。

## 分层

- `General`: 当前 NeoMat 规格的可执行契约。
- `Regression`: 对 bug、竞态或脆弱集成路径的窄范围复现；除非被合并进更完整的场景，否则不应继续膨胀。
- `General with regression capsules`: 主要覆盖当前规格，同时保留少量具名的一次性保护用例。
- `Support harness`: 共享 driver、probe、encoder 或场景；这些文件本身不应承载断言。

## 当前清单

| 区域 | General | General with regression capsules | Regression | Support harness |
| --- | --- | --- | --- | --- |
| Conv taskgen | `ConvAddressGenSpec`, `ConvConsumerTaskGenSpec`, `ConvPostProcessTaskGenSpec` | `ConvAProducerTaskGenSpec`, `ConvBProducerTaskGenSpec`, `ConvATileLoadSpec`, `ConvBTileLoadSpec`, `ConvTaskGenSpec` | `ConvTaskGenRealFlowSpec`, `ConvTileLoadWithMemIssueSpec`, `ConvWritebackIntegrationSpec` | |
| MatTop / control | `MatControlStatusRegistersSpec`, `MatTopDecodeSpec`, `MatTopSetPtrSpec`, `MatTopScaleContextSpec`, `MatTopDataTypeSpec`, `MatTopMatCommandSpec` | `MatTopConvPackSpec`, `MatTopConvSpec` | `MatTopConvCommandSpec` | `NeoMatTestSupport` |
| Exec / scale / postprocess | `MatExecScaleConnectSpec`, `MatMemIssueSpec`, `MatOperandPackerSpec`, `MatTaskRouteStateSpec` | `MatPostProcessClearSpec`, `MatScaleRegistersSpec`, `MatTileRegistersSpec` | `MatExecBF16OneHotProbeSpec`, `MatExecPostProcessPairProbeSpec`, `MatExecScaleAckSpec` | `MatExecBF16OneHotProbe`, `MatExecPostProcessPairProbe`, `MatExecReductionProbe` |

## 审核记录

- `MatTopDecodeSpec` 作为编码契约仍然有用，但它的 probe 会镜像 decode 方程。后续 decode 覆盖优先通过真实 `MatTop` 观察来完成。
- `MatTopConvCommandSpec`、`MatTopConvPackSpec` 和 `MatTopConvSpec` 在 CSR 写入不干扰以及 conv command packing 上有重叠。除非轻量 probe 明显更便宜且更稳妥，新覆盖应放到真实 `MatTop` 路径里。
- `ConvATileLoadSpec` 和 `ConvBTileLoadSpec` 重复了较多 one-hot harness 逻辑。后续修改应抽出共享 tile-load support，而不是继续追加 first/second tile 变体。
- `MatScaleRegistersSpec` 是主要的 scale-window 契约，但也包含几个 regression capsule。优先添加表驱动的窗口场景，而不是继续追加更长的脚本式用例。
- `MatExecReductionProbe` 目前没有归属的 Spec。若 reduction accumulation 需要自动覆盖，应补一个 owner spec；若长期不用，则删除该 harness。

## 待考虑覆盖缺口

- `MatControlStatusRegistersSpec` 中的 CSR 读响应行为。
- 通过公开副作用观察的真实 `MatTop` decode 表，而不是镜像 decode 逻辑。
- 在一个紧凑场景中覆盖 conv 顶层对 stride、padding、dilation、swizzle、dimension 和 MMA 字段的 packing。
- 启用 scale 的 `ConvTaskGen` 集成覆盖，用于验证 A/B scale 元数据传播、window start、count 和 row mask。
- `MatScaleRegistersSpec` 中 B 侧 scale padding / tail 的基本保护。
- 如果 reduction accumulation 成为维护行为，为 `MatExecReductionProbe` 补一个小型 owner spec。
