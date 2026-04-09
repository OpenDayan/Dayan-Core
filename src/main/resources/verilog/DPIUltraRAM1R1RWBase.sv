//  Xilinx UltraRAM Simple Dual Port.  This code implements
//  a parameterizable UltraRAM block with 1 Read and 1 write
//  when addra == addrb, old data will show at doutb
// Fixed 2 Cycle Latency
module DPIUltraRAM1R1RWBase #(
    parameter AWIDTH = 12,   // Address Width
    parameter DWIDTH = 64    // Data Width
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

`ifndef SYNTHESIS
    import "DPI-C" function longint UltraRamRead(
        input  int id,
        input  int raddr
    );

    import "DPI-C" function longint UltraRamWrite(
        input  int id,
        input  int byte_enable,
        input  int waddr,
        input  longint wdata
    );

    /* verilator lint_off WIDTHEXPAND */
    reg [DWIDTH-1:0] readreg0, readreg1;
    reg [63:0] wret;
    always @(posedge core_clk) begin
        if(enable1) readreg1 <= UltraRamRead(id, addr1);
        if(enable0) begin
            if(write_enable0) wret <= UltraRamWrite(id, byte_enable0, addr0, din0);
            else readreg0 <= UltraRamRead(id, addr0);
        end
    end

    reg read_enable0_q, read_enable1_q;
    always @(posedge core_clk) begin
        read_enable0_q <= enable0 && !write_enable0;
        read_enable1_q <= enable1;
        if(read_enable0_q) dout0 <= readreg0;
        if(read_enable1_q) dout1 <= readreg1;
    end
    /* verilator lint_on WIDTHEXPAND */
`else
    UltraRAM1R1RWBase #(
        .AWIDTH(AWIDTH),
        .DWIDTH(DWIDTH)
    ) base (
        .core_clk(core_clk),
        .reset(reset),

        .enable0(enable0),
        .write_enable0(write_enable0),
        .byte_enable0(byte_enable0),
        .din0(din0),
        .addr0(addr0),
        .dout0(dout0),

        .enable1(enable1),
        .addr1(addr1),
        .dout1(dout1),

        .id(id)
    );
`endif

    // TODO: ADD SRAM IP HERE

endmodule
