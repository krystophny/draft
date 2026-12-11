module riscv_cpu_tb;

    reg clk;
    reg rst;
    wire [63:0] pc_out;
    wire [31:0] instruction;
    reg [31:0] instr_mem_data;
    wire [63:0] instr_mem_addr;
    reg [63:0] data_mem_rdata;
    wire [63:0] data_mem_addr;
    wire [63:0] data_mem_wdata;
    wire data_mem_we;
    wire [7:0] data_mem_be;
    
    // Simple instruction memory
    reg [31:0] instr_mem [0:1023];
    
    // Simple data memory
    reg [63:0] data_mem [0:1023];
    
    // CPU instance
    riscv_cpu cpu (
        .clk(clk),
        .rst(rst),
        .pc_out(pc_out),
        .instruction(instruction),
        .instr_mem_data(instr_mem_data),
        .instr_mem_addr(instr_mem_addr),
        .data_mem_rdata(data_mem_rdata),
        .data_mem_addr(data_mem_addr),
        .data_mem_wdata(data_mem_wdata),
        .data_mem_we(data_mem_we),
        .data_mem_be(data_mem_be)
    );
    
    // Clock generation
    always #5 clk = ~clk;
    
    // Memory interfaces
    always @(*) begin
        instr_mem_data = instr_mem[instr_mem_addr[11:2]];
    end
    
    always @(*) begin
        data_mem_rdata = data_mem[data_mem_addr[11:3]];
    end
    
    always @(posedge clk) begin
        if (data_mem_we) begin
            data_mem[data_mem_addr[11:3]] <= data_mem_wdata;
        end
    end
    
    // Test program
    initial begin
        clk = 0;
        rst = 1;
        
        // Initialize instruction memory with simple test program
        // ADDI x1, x0, 10    (0x00a00093)
        instr_mem[0] = 32'h00a00093;
        
        // ADDI x2, x0, 20    (0x01400113)
        instr_mem[1] = 32'h01400113;
        
        // ADD x3, x1, x2     (0x002081b3)
        instr_mem[2] = 32'h002081b3;
        
        // SW x3, 0(x0)       (0x00302023)
        instr_mem[3] = 32'h00302023;
        
        // LW x4, 0(x0)       (0x00002203)
        instr_mem[4] = 32'h00002203;
        
        // Initialize other memory locations
        for (integer i = 5; i < 1024; i = i + 1) begin
            instr_mem[i] = 32'h00000013; // NOP (ADDI x0, x0, 0)
        end
        
        for (integer i = 0; i < 1024; i = i + 1) begin
            data_mem[i] = 64'h0;
        end
        
        // Reset sequence
        #10 rst = 0;
        
        // Run for several clock cycles
        #100;
        
        // Check results
        $display("Test Results:");
        $display("x1 = %d (expected: 10)", cpu.registers[1]);
        $display("x2 = %d (expected: 20)", cpu.registers[2]);
        $display("x3 = %d (expected: 30)", cpu.registers[3]);
        $display("x4 = %d (expected: 30)", cpu.registers[4]);
        $display("data_mem[0] = %d (expected: 30)", data_mem[0]);
        
        if (cpu.registers[1] == 64'd10 && 
            cpu.registers[2] == 64'd20 && 
            cpu.registers[3] == 64'd30 && 
            cpu.registers[4] == 64'd30 && 
            data_mem[0] == 64'd30) begin
            $display("TEST PASSED!");
        end else begin
            $display("TEST FAILED!");
        end
        
        $finish;
    end
    
    // Monitor signals
    initial begin
        $monitor("Time: %0t, PC: %h, Instr: %h, x1: %d, x2: %d, x3: %d, x4: %d", 
                 $time, pc_out, instruction, cpu.registers[1], cpu.registers[2], 
                 cpu.registers[3], cpu.registers[4]);
    end
    
endmodule