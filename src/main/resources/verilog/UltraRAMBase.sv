//  Xilinx UltraRAM Simple Dual Port.  This code implements
//  a parameterizable UltraRAM block with 1 Read and 1 write
//  when addr0 == add1, old data will show at doutb
// Fixed 2 Cycle Latency
module UltraRAMBase #(
    parameter AWIDTH = 12,   // Address Width
    parameter DWIDTH = 72,  // Data Width
    parameter ID = 1         // Unique ID of URAM
) (
    input wire core_clk,               // Clock
    input wire reset,                  // Reset

    // Port 0 - Read or Write Port
    input wire enable0,
    input wire write_enable0,
    input wire [DWIDTH/8-1:0] byte_enable0,
    input wire [DWIDTH-1:0] din0,      // Data In 0
    input wire [AWIDTH-1:0] addr0,     // Address 0
    output reg [DWIDTH-1:0] dout0,     // Data Output 0

    // Port 1 - Read Only Port
    input wire enable1,
    input wire [AWIDTH-1:0] addr1,     // Address B
    output reg [DWIDTH-1:0] dout1,     // Data Output B

    input wire[31:0] id
);

(* ram_style = "ultra" *)
reg [DWIDTH-1:0] mem [(1<<AWIDTH)-1:0];        // Memory Declaration
reg [DWIDTH-1:0] readreg0, readreg1;

always @(posedge core_clk) begin
    if(enable1) readreg1 <= mem[addr1];
    if(enable0) begin
        if(write_enable0) begin
            for(integer i = 0; i < (DWIDTH/8); i = i + 1) begin
                if(byte_enable0[i]) mem[addr0][i * 8 +: 8] <= din0[i * 8 +: 8];
            end
        end else begin
            readreg0 <= mem[addr0];
        end
    end
end

reg enable0_q;
always @(posedge core_clk) begin
    if(reset) enable0_q <= '0;
    else enable0_q <= enable0;
    if(enable0_q) dout0 <= readreg0;
end

reg enable1_q;
always @(posedge core_clk) begin
    if(reset) enable1_q <= '0;
    else enable1_q <= enable1;
    if(enable1_q) dout1 <= readreg1;
end

endmodule
