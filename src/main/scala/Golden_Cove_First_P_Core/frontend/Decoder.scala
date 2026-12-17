import chisel3._
import chisel3.util._

// Right now this Decoder only handles R, I and J-type instructions

// My decoder hands the decoded instruction, that is the input signal to the Main Core
class Decoder extends Module {
    val io = IO(new Bundle {
    val instructionToDecode = Input(UInt(32.W))

    val useImm = Output(Bool())
    val outputForCore = Output(new AluControl())
  })

    val opcode = io.instructionToDecode(6, 0)
    io.useImm := false.B

    io.outputForCore.aluOp := AluOp.ADD

    // R-type instruction
    when(opcode === "b0110011".U) { // Register-Register Opcode
        val funct3 = io.instructionToDecode(14, 12)
        val funct7 = io.instructionToDecode(31, 25)
        // All R-type instructions
        when(funct3 === "b000".U && funct7 === "b0000000".U) {
            io.outputForCore.aluOp := AluOp.ADD
        } .elsewhen(funct3 === "b000".U && funct7 === "b0100000".U) {
            io.outputForCore.aluOp := AluOp.SUB
        } .elsewhen(funct3 === "b001".U && funct7 === "b0000000".U){
            io.outputForCore.aluOp := AluOp.SLL
        } .elsewhen(funct3 === "b010".U && funct7 === "b0000000".U){
            io.outputForCore.aluOp := AluOp.SILTS
        } .elsewhen(funct3 === "b011".U && funct7 === "b0000000".U){
            io.outputForCore.aluOp := AluOp.SILTU
        } .elsewhen(funct3 === "b100".U && funct7 === "b0000000".U){
            io.outputForCore.aluOp := AluOp.XOR
        } .elsewhen(funct3 === "b101".U && funct7 === "b0000000".U){
            io.outputForCore.aluOp := AluOp.SRL
        } .elsewhen(funct3 === "b101".U && funct7 === "b0100000".U){
            io.outputForCore.aluOp := AluOp.SRA
        } .elsewhen(funct3 === "b110".U && funct7 === "b0000000".U){
            io.outputForCore.aluOp := AluOp.OR
        } .elsewhen(funct3 === "b111".U && funct7 === "b0000000".U){
            io.outputForCore.aluOp := AluOp.AND
        }

    }

    // I-type instruction
    .elsewhen(opcode === "b0010011".U){ // Register-Immediate Opcode
        val funct3 = io.instructionToDecode(14, 12)
        io.useImm := true.B
        when(funct3 === "b000".U) {
            io.outputForCore.aluOp := AluOp.ADD
        } .elsewhen(funct3 === "b001".U){
            io.outputForCore.aluOp := AluOp.SLL
        } .elsewhen(funct3 === "b010".U){
            io.outputForCore.aluOp := AluOp.SILTS
        } .elsewhen(funct3 === "b011".U){
            io.outputForCore.aluOp := AluOp.SILTU
        } .elsewhen(funct3 === "b100".U){
            io.outputForCore.aluOp := AluOp.XOR
        } .elsewhen(funct3 === "b101".U && io.instructionToDecode(11, 5) === "b0000000".U){
            io.outputForCore.aluOp := AluOp.SRL
        } .elsewhen(funct3 === "b101".U && io.instructionToDecode(11, 5) === "b0100000".U){
            io.outputForCore.aluOp := AluOp.SRA
        } .elsewhen(funct3 === "b110".U){
            io.outputForCore.aluOp := AluOp.OR
        } .elsewhen(funct3 === "b111".U){
            io.outputForCore.aluOp := AluOp.AND
        }
    }

    // J-type instruction
    .elsewhen(opcode === "b1101111".U){ // JAL instruction(unconditonal jump instruction to a target address)
        io.outputForCore.aluOp := AluOp.JAL
    }

    .elsewhen(opcode === "b1100111".U){
        io.outputForCore.aluOp := AluOp.JALR
    }

    // B-type instruction
    .elsewhen(opcode === "b1100011".U){
        val funct3 = io.instructionToDecode(14, 12)
        when(funct3 === "b000".U) {
            io.outputForCore.aluOp := AluOp.BEQ
        } .elsewhen(funct3 === "b001".U){
            io.outputForCore.aluOp := AluOp.BNE
        } .elsewhen(funct3 === "b100".U){
            io.outputForCore.aluOp := AluOp.BLT
        } .elsewhen(funct3 === "b101".U){
            io.outputForCore.aluOp := AluOp.BGE
        } .elsewhen(funct3 === "b110".U){
            io.outputForCore.aluOp := AluOp.BLTU
        } .elsewhen(funct3 === "b111".U){
            io.outputForCore.aluOp := AluOp.BGEU
        }
    } 
}
