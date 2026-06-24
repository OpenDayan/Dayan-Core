// 4x4 无符号移位相加乘法器 — 纯组合逻辑
// 从 fused_signed_dot2_base_reg 中提取乘法器核心
//
// 原理: a × b = Σ (a · b[i] · 2^i), i=0..3
// 每个部分积 = a & {4{b[i]}}  ← b 的 bit i 门控 a 的全部 bit
// 部分积按权重 0/1/2/3 移位后相加 → 8-bit 积

module U4MulBase (
    input  wire [3:0] a,
    input  wire [3:0] b,
    output wire [7:0] c
);

    // 部分积生成 — ~(~a | ~bit_sel) 等价于 a & {4{b[i]}}
    wire [3:0] pp0 = ~(~a | {4{~b[0]}});   // a x b[0], weight 0
    wire [3:0] pp1 = ~(~a | {4{~b[1]}});   // a x b[1], weight 1
    wire [3:0] pp2 = ~(~a | {4{~b[2]}});   // a x b[2], weight 2
    wire [3:0] pp3 = ~(~a | {4{~b[3]}});   // a x b[3], weight 3

    // 移位相加
    assign c = {4'b0, pp0}        // pp0 << 0
             + {3'b0, pp1, 1'b0}  // pp1 << 1
             + {2'b0, pp2, 2'b0}  // pp2 << 2
             + {1'b0, pp3, 3'b0}; // pp3 << 3

endmodule
