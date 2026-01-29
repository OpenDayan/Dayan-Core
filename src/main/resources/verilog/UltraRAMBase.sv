//  Xilinx UltraRAM Simple Dual Port.  This code implements
//  a parameterizable UltraRAM block with 1 Read and 1 write
//  when addr0 == add1, old data will show at doutb
// Fixed 2 Cycle Latency
module UltraRAMBase #(
    parameter AWIDTH = 12,  // Address Width
    parameter DWIDTH = 72,  // Data Width
    parameter ID = 1,       // Unique ID of URAM
    parameter SINGAL_PORT = 0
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

if(AWIDTH == 11 && DWIDTH == 64 && SINGAL_PORT) begin : gen_uram_1rw
    initial begin
        $display("USING SINGAL Ports SRAM IP for 2048x64 UltraRAM");
    end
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
end else if(AWIDTH == 12 && DWIDTH == 64) begin : gen_uram_1r1rw
    initial begin
        $display("USING DUAL Ports SRAM IP for 4096x64 UltraRAM");
    end
    sadsls0c4l2p4096x64m4b4w0c1p0d0r3s2z1rw00 core(
        // Output
        .QPA(dout0),
        .QPB(dout1),

        // Input
        .ADRA(addr0),
        .DA(din0),
        // .WEA({
        //     {8{byte_enable0[7]}},
        //     {8{byte_enable0[6]}},
        //     {8{byte_enable0[5]}},
        //     {8{byte_enable0[4]}},
        //     {8{byte_enable0[3]}},
        //     {8{byte_enable0[2]}},
        //     {8{byte_enable0[1]}},
        //     {8{byte_enable0[0]}}
        //     }),
        .WEA(write_enable0),
        .MEA(enable0),
        .CLKA(core_clk),

        .RSCIN('0),
        .RSCEN('0),
        .RSCRST('0),
        .RSCLK('0),
        .FISO('0),
        .TADRA('0),
        .TDA('0),
        .TWEA('0),
        .TMEA('0),
        .TCLKA('0),
        .BISTEA('0),
        .TEST1A('0),
        .TEST_RNMA('0),
        .RMEA('0),
        .RMA('0),
        .CDA('0),
        .CAPTA('0),
        .PIPEMEA('1),
        .TPIPEMEA('0),
        .TCLKEA('0),
        .STICKYA('0),                          
        .SI_Q_LA('0),                          
        .SI_Q_HA('0),                          
        .SI_D_LA('0),                          
        .SI_D_HA('0),                          
        .SE_QA('0),                            
        .SE_INA('0),                           
        .SI_CNTRA('0),                         
        .DFTCLKEN('0),                         
        .DFTMASK('0),                          
        .LS('0),                               
        .BC1('0),                              
        .BC2('0),

        .ADRB(addr1),
        .DB('0),
        .WEB('0),
        .MEB(enable1),
        .CLKB(core_clk),

        .TADRB('0),
        .TDB('0),
        .TWEB('0),
        .TMEB('0),
        .TCLKB('0),
        .BISTEB('0),
        .TEST1B('0),
        .TEST_RNMB('0),
        .RMEB('0),
        .RMB('0),
        .CDB('0),
        .CAPTB('0),
        .PIPEMEB('1),
        .TPIPEMEB('0),
        .TCLKEB('0),
        .STICKYB('0),                          
        .SI_Q_LB('0),                          
        .SI_Q_HB('0),                          
        .SI_D_LB('0),                          
        .SI_D_HB('0),                          
        .SE_QB('0),                            
        .SE_INB('0),                           
        .SI_CNTRB('0)
    );
end else begin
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
end

endmodule
