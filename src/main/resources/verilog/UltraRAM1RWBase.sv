//  Xilinx UltraRAM Simple Dual Port.  This code implements
//  a parameterizable UltraRAM block with 1 Read and 1 write
//  when addra == addrb, old data will show at doutb
// Fixed 2 Cycle Latency
module DPIUltraRAM1RWBase #(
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
    reg [DWIDTH-1:0] readreg0;
    reg [63:0] wret;
    always @(posedge core_clk) begin
        if(enable0) begin
            if(write_enable0) wret <= UltraRamWrite(id, byte_enable0, addr0, din0);
            else readreg0 <= UltraRamRead(id, addr0);
        end
    end

    reg read_enable0_q;
    always @(posedge core_clk) begin
        read_enable0_q <= enable0 && !write_enable0;
        if(read_enable0_q) dout0 <= readreg0;
    end
    /* verilator lint_on WIDTHEXPAND */
`else
    UltraRAMBase #(
        .AWIDTH(AWIDTH),
        .DWIDTH(DWIDTH),
        .SINGAL_PORT(1)
    ) base (
        .core_clk(core_clk),
        .reset(reset),

        .enable0(enable0),
        .write_enable0(write_enable0),
        .byte_enable0(byte_enable0),
        .din0(din0),
        .addr0(addr0),
        .dout0(dout0),

        .enable1(1'b0),
        .addr1('0),
        .dout1(),

        .id(id)
    );
`endif

    // TODO: ADD SRAM IP HERE

endmodule
