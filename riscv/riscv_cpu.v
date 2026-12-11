module riscv_cpu (
    input wire clk,
    input wire rst,
    output wire [63:0] pc_out,
    output wire [31:0] instruction,
    input wire [31:0] instr_mem_data,
    output wire [63:0] instr_mem_addr,
    input wire [63:0] data_mem_rdata,
    output wire [63:0] data_mem_addr,
    output wire [63:0] data_mem_wdata,
    output wire data_mem_we,
    output wire [7:0] data_mem_be
);

    // Program Counter
    reg [63:0] pc;
    wire [63:0] pc_next;
    
    // Register File
    reg [63:0] registers [31:0];
    wire [4:0] rs1, rs2, rd;
    wire [63:0] rs1_data, rs2_data;
    
    // Instruction Decode
    wire [6:0] opcode;
    wire [2:0] funct3;
    wire [6:0] funct7;
    wire [63:0] imm;
    
    // Control Signals
    wire reg_write;
    wire mem_read;
    wire mem_write;
    wire branch;
    wire jump;
    wire [1:0] alu_op;
    wire alu_src;
    wire mem_to_reg;
    
    // ALU
    wire [63:0] alu_a, alu_b;
    wire [63:0] alu_result;
    wire alu_zero;
    wire [3:0] alu_control;
    
    // Data Path
    wire [63:0] write_data;
    wire pc_src;
    wire [63:0] branch_target;
    
    assign pc_out = pc;
    assign instruction = instr_mem_data;
    assign instr_mem_addr = pc;
    
    // Program Counter Logic
    always @(posedge clk or posedge rst) begin
        if (rst)
            pc <= 64'h0;
        else
            pc <= pc_next;
    end
    
    assign pc_next = (pc_src) ? branch_target : pc + 4;
    assign pc_src = (branch & alu_zero) | jump;
    assign branch_target = pc + imm;
    
    // Instruction Decode
    assign opcode = instr_mem_data[6:0];
    assign rd = instr_mem_data[11:7];
    assign funct3 = instr_mem_data[14:12];
    assign rs1 = instr_mem_data[19:15];
    assign rs2 = instr_mem_data[24:20];
    assign funct7 = instr_mem_data[31:25];
    
    // Immediate Generation
    reg [63:0] imm_gen;
    always @(*) begin
        case (opcode)
            7'b0010011, 7'b0000011: // I-type (ADDI, LW, etc.)
                imm_gen = {{52{instr_mem_data[31]}}, instr_mem_data[31:20]};
            7'b0100011: // S-type (SW, etc.)
                imm_gen = {{52{instr_mem_data[31]}}, instr_mem_data[31:25], instr_mem_data[11:7]};
            7'b1100011: // B-type (BEQ, etc.)
                imm_gen = {{51{instr_mem_data[31]}}, instr_mem_data[31], instr_mem_data[7], instr_mem_data[30:25], instr_mem_data[11:8], 1'b0};
            7'b1101111: // J-type (JAL)
                imm_gen = {{43{instr_mem_data[31]}}, instr_mem_data[31], instr_mem_data[19:12], instr_mem_data[20], instr_mem_data[30:21], 1'b0};
            7'b0110111: // U-type (LUI)
                imm_gen = {{32{instr_mem_data[31]}}, instr_mem_data[31:12], 12'b0};
            default:
                imm_gen = 64'b0;
        endcase
    end
    assign imm = imm_gen;
    
    // Register File
    assign rs1_data = (rs1 == 5'b0) ? 64'b0 : registers[rs1];
    assign rs2_data = (rs2 == 5'b0) ? 64'b0 : registers[rs2];
    
    always @(posedge clk) begin
        if (reg_write && rd != 5'b0)
            registers[rd] <= write_data;
    end
    
    // Control Unit
    reg reg_write_ctrl, mem_read_ctrl, mem_write_ctrl, branch_ctrl, jump_ctrl;
    reg [1:0] alu_op_ctrl;
    reg alu_src_ctrl, mem_to_reg_ctrl;
    
    always @(*) begin
        case (opcode)
            7'b0110011: begin // R-type
                reg_write_ctrl = 1'b1;
                mem_read_ctrl = 1'b0;
                mem_write_ctrl = 1'b0;
                branch_ctrl = 1'b0;
                jump_ctrl = 1'b0;
                alu_op_ctrl = 2'b10;
                alu_src_ctrl = 1'b0;
                mem_to_reg_ctrl = 1'b0;
            end
            7'b0010011: begin // I-type (ADDI, etc.)
                reg_write_ctrl = 1'b1;
                mem_read_ctrl = 1'b0;
                mem_write_ctrl = 1'b0;
                branch_ctrl = 1'b0;
                jump_ctrl = 1'b0;
                alu_op_ctrl = 2'b10;
                alu_src_ctrl = 1'b1;
                mem_to_reg_ctrl = 1'b0;
            end
            7'b0000011: begin // Load
                reg_write_ctrl = 1'b1;
                mem_read_ctrl = 1'b1;
                mem_write_ctrl = 1'b0;
                branch_ctrl = 1'b0;
                jump_ctrl = 1'b0;
                alu_op_ctrl = 2'b00;
                alu_src_ctrl = 1'b1;
                mem_to_reg_ctrl = 1'b1;
            end
            7'b0100011: begin // Store
                reg_write_ctrl = 1'b0;
                mem_read_ctrl = 1'b0;
                mem_write_ctrl = 1'b1;
                branch_ctrl = 1'b0;
                jump_ctrl = 1'b0;
                alu_op_ctrl = 2'b00;
                alu_src_ctrl = 1'b1;
                mem_to_reg_ctrl = 1'b0;
            end
            7'b1100011: begin // Branch
                reg_write_ctrl = 1'b0;
                mem_read_ctrl = 1'b0;
                mem_write_ctrl = 1'b0;
                branch_ctrl = 1'b1;
                jump_ctrl = 1'b0;
                alu_op_ctrl = 2'b01;
                alu_src_ctrl = 1'b0;
                mem_to_reg_ctrl = 1'b0;
            end
            7'b1101111: begin // JAL
                reg_write_ctrl = 1'b1;
                mem_read_ctrl = 1'b0;
                mem_write_ctrl = 1'b0;
                branch_ctrl = 1'b0;
                jump_ctrl = 1'b1;
                alu_op_ctrl = 2'b00;
                alu_src_ctrl = 1'b0;
                mem_to_reg_ctrl = 1'b0;
            end
            default: begin
                reg_write_ctrl = 1'b0;
                mem_read_ctrl = 1'b0;
                mem_write_ctrl = 1'b0;
                branch_ctrl = 1'b0;
                jump_ctrl = 1'b0;
                alu_op_ctrl = 2'b00;
                alu_src_ctrl = 1'b0;
                mem_to_reg_ctrl = 1'b0;
            end
        endcase
    end
    
    assign reg_write = reg_write_ctrl;
    assign mem_read = mem_read_ctrl;
    assign mem_write = mem_write_ctrl;
    assign branch = branch_ctrl;
    assign jump = jump_ctrl;
    assign alu_op = alu_op_ctrl;
    assign alu_src = alu_src_ctrl;
    assign mem_to_reg = mem_to_reg_ctrl;
    
    // ALU Control
    reg [3:0] alu_control_reg;
    always @(*) begin
        case (alu_op)
            2'b00: alu_control_reg = 4'b0010; // ADD for load/store
            2'b01: alu_control_reg = 4'b0110; // SUB for branch
            2'b10: begin
                case ({funct7[5], funct3})
                    4'b0000: alu_control_reg = 4'b0010; // ADD
                    4'b1000: alu_control_reg = 4'b0110; // SUB
                    4'b0111: alu_control_reg = 4'b0000; // AND
                    4'b0110: alu_control_reg = 4'b0001; // OR
                    default: alu_control_reg = 4'b0010; // ADD
                endcase
            end
            default: alu_control_reg = 4'b0010; // ADD
        endcase
    end
    assign alu_control = alu_control_reg;
    
    // ALU
    assign alu_a = rs1_data;
    assign alu_b = alu_src ? imm : rs2_data;
    
    reg [63:0] alu_result_reg;
    always @(*) begin
        case (alu_control)
            4'b0000: alu_result_reg = alu_a & alu_b; // AND
            4'b0001: alu_result_reg = alu_a | alu_b; // OR
            4'b0010: alu_result_reg = alu_a + alu_b; // ADD
            4'b0110: alu_result_reg = alu_a - alu_b; // SUB
            default: alu_result_reg = 64'b0;
        endcase
    end
    assign alu_result = alu_result_reg;
    assign alu_zero = (alu_result == 64'b0);
    
    // Write Back
    assign write_data = jump ? (pc + 4) : (mem_to_reg ? data_mem_rdata : alu_result);
    
    // Memory Interface
    assign data_mem_addr = alu_result;
    assign data_mem_wdata = rs2_data;
    assign data_mem_we = mem_write;
    assign data_mem_be = 8'hFF; // Simple byte enable for 64-bit writes
    
endmodule