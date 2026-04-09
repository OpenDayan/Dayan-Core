//  Xilinx UltraRAM Simple Dual Port.  This code implements
//  a parameterizable UltraRAM block with 1 Read and 1 write
//  when addr0 == add1, old data will show at doutb
// Fixed 2 Cycle Latency
module UltraRAM1RWBase #(
    parameter AWIDTH = 12,  // Address Width
    parameter DWIDTH = 72,  // Data Width
    parameter ID = 1,       // Unique ID of URAM
    parameter ASIC = 0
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

if(ASIC == 1 && AWIDTH == 11 && DWIDTH == 64) begin : gen_uram_1rw
    initial begin
        $display("USING SINGAL Ports SRAM IP for 2048x64 UltraRAM");
    end
    // TODO: FIXME
    sacrls0c4ULTRALOW1p2048x64m4b2w0c0p0d0r1s2z1rw00 core(
        // Output
        .QP(dout0),

        // Input
        .ADR(addr0),
        .D(din0),
        .WE(write_enable0),
        .ME(enable0),
        .CLK(core_clk),

        .RSCIN('0),
        .RSCEN('0),
        .RSCRST('0),
        .RSCLK('0),
        .FISO('0),
        .TADR('0),
        .TD('0),
        .TWE('0),
        .TME('0),
        .TCLK('0),
        .BISTE('0),
        .TEST1('0),
        .TEST_RNM('0),
        .RME('0),
        .RM('0),
        .CD('0),
        .CAPT('0),
        .PIPEME('1),
        .TPIPEME('0),
        .TCLKE('0),
        .STICKY('0),
        .SI_Q('0),
        .SI_D('0),
        .SE_Q('0),
        .SE_IN('0),
        .SI_CNTR('0),
        .DFTCLKEN('0),
        .DFTMASK('0),
        .LS('0),
        .BC1('0),
        .BC2('0)
    );
end else begin
    (* ram_style = "ultra" *)
    reg [DWIDTH-1:0] mem [(1<<AWIDTH)-1:0];        // Memory Declaration
    reg [DWIDTH-1:0] readreg0;

    always @(posedge core_clk) begin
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
end

endmodule
