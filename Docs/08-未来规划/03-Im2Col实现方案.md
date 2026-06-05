# Im2Col 硬件单元实现方案

## 快速参考

### 支持的卷积配置速查表

| 参数 | 范围 | 默认 | 说明 |
|------|------|------|------|
| 数据类型 | FP8, BF16 | BF16 | 通过 CSR 选择 |
| 输入 H/W | 1-2048 | 224 | 图像尺寸 |
| 通道 C | 1-2048 | 3 | 输入通道 |
| 卷积核 KH/KW | 1-15 | 3 | 支持 1×1, 3×3, 5×5, 7×7 |
| 输出通道 F | 1-2048 | 64 | 滤波器数量 |
| Padding P | 0-15 | 1 | 边界填充 |
| Stride S | 1-8 | 1 | 滑动步长 |
| Dilation D | 1-4 | 1 | 空洞卷积（可选） |

### URAM 访问特性

- **对齐**: 8B (64-bit)
- **最大请求数**: 32 读/写请求/周期
- **读延迟**: 7 周期
- **写延迟**: 5 周期
- **数据宽度**: 64-bit 每端口

---

## 文件结构

```
src/main/scala/rvtng/im2col/
├── Im2ColParams.scala          # [1/10] 参数配置
├── Im2ColBundle.scala          # [2/10] 接口定义
├── Im2ColCSR.scala             # [3/10] 控制寄存器
├── Im2ColTaskGen.scala         # [4/10] 任务生成
├── Im2ColAddrGen.scala         # [5/10] 地址生成
├── Im2ColWindowExtractor.scala # [6/10] 窗口提取
├── Im2ColDataPath.scala        # [7/10] 数据通路
├── Im2ColMemInterface.scala    # [8/10] 存储器接口
├── Im2ColTop.scala             # [9/10] 顶层模块
└── Im2ColTestTop.scala         # [10/10] 测试顶层

src/test/scala/rvtng/neomat/
└── Im2ColTestTopSpec.scala     # ScalaTest + ChiselSim 测试
```

---

## 核心算法

### Im2Col 基本原理

对于每个输出位置 (oh, ow)，提取输入窗口：

```
输出位置数量: OH × OW
  OH = (H + 2×P_H - D_H×(KH-1) - 1) / S_H + 1
  OW = (W + 2×P_W - D_W×(KW-1) - 1) / S_W + 1

每个窗口大小: KH × KW × C 元素

输入窗口坐标:
  对于每个 kh in [0, KH-1], kw in [0, KW-1], c in [0, C-1]:
    ih = oh × S_H - P_H + kh × D_H
    iw = ow × S_W - P_W + kw × D_W
    若 ih 在 [0, H-1] 且 iw 在 [0, W-1]，则读取输入
    否则使用 padding 值

输出地址:
  output_base + (oh × OW + ow) × (KH × KW × C) × elem_size
```

### 优化后的数据流

```
阶段 1: 读取完整行 (H 行 × W × C)
  └─ 利用数据局部性，减少重复读取

阶段 2: 行缓冲存储 KH 行
  └─ 滑动窗口更新，每次移出旧行，移入新行

阶段 3: 从行缓冲提取窗口
  └─ 并行提取 KH×KW×C 元素

阶段 4: Padding 处理
  └─ 边界检测和填充

阶段 5: 数据重排和写入
  └─ 展平为向量，批量写入 URAM
```

---

## 实现优先级

### P0 - 最小可行版本 (MVP)
- [ ] 3×3 卷积，stride=1, padding=1
- [ ] FP8/BF16 支持
- [ ] 基础地址生成
- [ ] 简单窗口提取（无行缓冲优化）
- [ ] URAM 读写接口
- [ ] 基本测试通过

### P1 - 常用配置支持
- [ ] 任意 KH/KW (1-15)
- [ ] 任意 stride (1-8)
- [ ] 任意 padding (0-15)
- [ ] 行缓冲优化
- [ ] 性能提升

### P2 - 完整功能
- [ ] Dilation 支持
- [ ] 双缓冲
- [ ] 与 MatTop 集成
- [ ] 端到端测试

---

## 关键模块接口

### Im2ColTop 接口

```scala
class Im2ColTop(params: Im2ColParams) extends Module {
  val io = IO(new Bundle {
    // 指令接口
    val instReq = Flipped(Decoupled(new TensorInst))
    val instResp = Decoupled(new TensorResp)
    val sbComp = Decoupled(new ScoreboardComp)
    val finish = Output(Bool())

    // URAM 接口
    val uramRReq0 = Vec(params.readPorts, Decoupled(new AdvURAMReq(...)))
    val uramRResp0 = Flipped(Vec(readChannel, Decoupled(Vec(...))))
    val uramWReq = Vec(params.writePorts, Decoupled(new AdvURAMReq(...)))
    val uramWData = Output(Vec(params.writePorts, UInt(64.W)))
    val uramWResp = Flipped(Vec(writeChannel, Decoupled(Vec(...))))
  })
}
```

### 寄存器映射

| 偏移 | 寄存器 | 读写 | 说明 |
|------|--------|------|------|
| 0x00 | CTRL | RW | [0]=启动, [1]=数据类型(0=BF16,1=FP8) |
| 0x08 | STATUS | RO | [0]=忙, [1]=完成, [2]=错误 |
| 0x10 | INPUT_H | RW | 输入高度 |
| 0x18 | INPUT_W | RW | 输入宽度 |
| 0x20 | INPUT_C | RW | 输入通道 |
| 0x28 | KERNEL_H | RW | 卷积核高度 |
| 0x30 | KERNEL_W | RW | 卷积核宽度 |
| 0x40 | PAD_H | RW | 高度 padding |
| 0x48 | PAD_W | RW | 宽度 padding |
| 0x50 | STRIDE_H | RW | 高度 stride |
| 0x58 | STRIDE_W | RW | 宽度 stride |
| 0x70 | INPUT_BASE | RW | 输入基地址 |
| 0x78 | OUTPUT_BASE | RW | 输出基地址 |
| 0x80 | PAD_VALUE | RW | Padding 值 |

---

## 测试用例

### 测试 1: 1×1 卷积 (最简单)
```
H=4, W=4, C=2, KH=1, KW=1, F=1, P=0, S=1
输入: 2 通道 4×4 特征图
预期输出: 2×4×4 = 32 元素列矩阵
```

### 测试 2: 3×3 卷积 stride=1 padding=1
```
H=5, W=5, C=2, KH=3, KW=3, P=1, S=1
输出尺寸: OH=5, OW=5
每个窗口: 3×3×2 = 18 元素
预期输出: 5×5×18 = 450 元素
```

### 测试 3: 7×7 卷积 stride=2 padding=3 (AlexNet 第一层)
```
H=224, W=224, C=3, KH=7, KW=7, P=3, S=2
输出尺寸: OH=112, OW=112
每个窗口: 7×7×3 = 147 元素
预期输出: 112×112×147 = 1,842,048 元素
```
