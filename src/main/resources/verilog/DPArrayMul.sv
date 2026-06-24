// DPArray 乘法器 Verilog 黑盒
// 替换 UnsignedMulBase 的占位实现，用于 DPUnit 乘法器宏单元替换
// 端口签名与 UnsignedMulBase BlackBox 一致

module DPArrayMul #(
    parameter AWIDTH = 4,
    parameter BWIDTH = 4
)(
    input  wire [AWIDTH-1:0]        a,
    input  wire [BWIDTH-1:0]        b,
    output wire [AWIDTH+BWIDTH-1:0] c
);

    // TODO: 替换为实际的乘法器实现
    assign c = a * b;

endmodule
