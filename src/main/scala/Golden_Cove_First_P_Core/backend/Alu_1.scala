import chisel3._
import chisel3.util._

// The Control Signal Bundle passed to the ALU
class AluControl extends Bundle {
  val aluOp = UInt(8.W) // property that can be anything from the AluOp object
}

object AluOp {
  val ADD = 0.U(8.W)
  val SUB = 1.U(8.W)
  val SLL = 2.U(8.W)
  val SILTS = 3.U(8.W)
  val SILTU = 4.U(8.W)
  val XOR = 5.U(8.W)
  val SRL = 6.U(8.W)
  val SRA = 7.U(8.W)
  val OR = 8.U(8.W)
  val AND = 9.U(8.W)

  val JAL = 10.U(8.W)
  val JALR = 17.U(8.W)

  val BEQ = 11.U(8.W)
  val BNE = 12.U(8.W)
  val BLT = 13.U(8.W)
  val BGE = 14.U(8.W)
  val BLTU = 15.U(8.W)
  val BGEU = 16.U(8.W)
}

class Alu extends Module {
  val io = IO(new Bundle {
    val in_a    = Input(UInt(32.W))
    val in_b    = Input(UInt(32.W))

    val raw_instruction_bits = Input(UInt(32.W))

    val pc_current = Input(UInt(32.W))
    val write_pc_address = Output(UInt(32.W))
    val write_register = Output(Bool())

    val ctrl    = Input(new AluControl()) // Control signals received
    val result  = Output(UInt(32.W))
  })

  // Set default output
  io.result := 0.U

  io.write_pc_address := 0.U

  io.write_register := false.B

  val signed_in_a = io.in_a.asSInt  // Everything inside the ALU computations is treated as signed 
  val signed_in_b = io.in_b.asSInt

  // Decode control signal to select operation
  switch(io.ctrl.aluOp) {

      // Computations
      is(AluOp.ADD)                       { io.result := (signed_in_a + signed_in_b).asUInt } // We casted back into Unsigned Int because UInt in Chisel is just bitvectors representing physical wires, the register file and MainCore also except input as UInt, Signed Integer is just used for arithmetic to generate adders using two's complement

      is(AluOp.SUB)                       { io.result := (signed_in_a - signed_in_b).asUInt }
      is(AluOp.SLL)        { io.result := (signed_in_a << signed_in_b(4, 0)).asUInt }
      is(AluOp.SILTS)   { io.result := Mux(signed_in_a < signed_in_b, 1.U, 0.U) }
      is(AluOp.SILTU) { io.result := Mux(io.in_a < io.in_b, 1.U, 0.U) }
      is(AluOp.XOR)                       { io.result := (signed_in_a ^ signed_in_b).asUInt }
      is(AluOp.SRL)       { io.result := (io.in_a >> io.in_b(4, 0)) } // requires unsigned integers, fills the other bits with zero
      is(AluOp.SRA)    { io.result := (signed_in_a >> io.in_b(4, 0)).asUInt } // requires first input to be signed
      is(AluOp.OR)                        { io.result := (signed_in_a | signed_in_b).asUInt }
      is(AluOp.AND)                       { io.result := (signed_in_a & signed_in_b).asUInt }


      // JAL can only jump +-1MiB range, as the instruction only allows 20-bit address
      is(AluOp.JAL) {
        io.write_register := true.B
        // this will store the very next instruction address(from the jump instruction) to the destination register
        io.result := io.pc_current + 4.U(32.W)

        // this extracts the scrambled 20-bit immediate address in the 32-bit instruction, imm21 because we add a 0 ourselves

        // Bit layout in JAL: inst[31] = imm[20], inst[19:12] = imm[19:12], inst[20] = imm[11], inst[30:21] = imm[10:1], also Cat concatanetes numbers from left to right that is the first arguement starts being written from left to right
        val imm21 = Cat(
          io.raw_instruction_bits(31),    
          io.raw_instruction_bits(19, 12),   
          io.raw_instruction_bits(20),       
          io.raw_instruction_bits(30, 21),   
          0.U(1.W)         
        )

        // Cat with fill will make 11 copies of the sign bit infront(Left) of the 21-bit immediate making it 32-bit sign extended as the jump could be negative that is an address behind the current PC address
        val offset32 = Cat(Fill(11, io.raw_instruction_bits(31)), imm21)

        // Add the 32-bit signed offset to the current 32-bit PC
        val jumpTarget = io.pc_current + offset32

        io.write_pc_address := jumpTarget
      }

      // JALR instruction, for function return addresses
      is(AluOp.JALR) {
        io.write_register := true.B

        io.result := io.pc_current + 4.U(32.W)

        val imm12 = io.raw_instruction_bits(31, 20) // extract the immediate

        val ext_imm32 = Cat(Fill(20, io.raw_instruction_bits(31)), imm12) 

        val raw_offset = io.in_a + ext_imm32 // add the offset to the register value

        val target_address = Cat(raw_offset(31, 1), 0.U(1.W))

        io.write_pc_address := target_address
      }


      // Branch instruction implementations, for now the logic is left reduantant(immediate is extracted in each branch related control signal) and will be fixed

      is(AluOp.BEQ) {
        when(io.in_a === io.in_b){

          val bImm13 = Cat(
          io.raw_instruction_bits(31), // imm[12] (sign bit)
          io.raw_instruction_bits(7), // imm[11]
          io.raw_instruction_bits(30, 25), // imm[10:5]
          io.raw_instruction_bits(11, 8), // imm[4:1]
          0.U(1.W) // imm[0] = 0
          )
                  
          val bOffset32 = Cat(Fill(19, io.raw_instruction_bits(31)), bImm13)
          val branchTarget = io.pc_current + bOffset32
          io.write_pc_address := branchTarget
        }
      }

      is(AluOp.BNE) {
        when(io.in_a =/= io.in_b){
          
          val bImm13 = Cat(
            io.raw_instruction_bits(31), 
            io.raw_instruction_bits(7),        
            io.raw_instruction_bits(30, 25),  
            io.raw_instruction_bits(11, 8),    
            0.U(1.W)        
          )

          val bOffset32  = Cat(Fill(19, io.raw_instruction_bits(31)), bImm13)
          val branchTarget = io.pc_current + bOffset32

          io.write_pc_address := branchTarget
        }
      }

      is(AluOp.BLT) {
        when(signed_in_a < signed_in_b){
          
          val bImm13 = Cat(
            io.raw_instruction_bits(31),       
            io.raw_instruction_bits(7),        
            io.raw_instruction_bits(30, 25), 
            io.raw_instruction_bits(11, 8),   
            0.U(1.W)       
          )

          val bOffset32  = Cat(Fill(19, io.raw_instruction_bits(31)), bImm13)
          val branchTarget = io.pc_current + bOffset32

          io.write_pc_address := branchTarget
        }
      }

      is(AluOp.BGE) {
        when(signed_in_a >= signed_in_b){
          
          val bImm13 = Cat(
            io.raw_instruction_bits(31),       
            io.raw_instruction_bits(7),        
            io.raw_instruction_bits(30, 25),  
            io.raw_instruction_bits(11, 8),    
            0.U(1.W)       
          )

          val bOffset32  = Cat(Fill(19, io.raw_instruction_bits(31)), bImm13)
          val branchTarget = io.pc_current + bOffset32

          io.write_pc_address := branchTarget
        }
      }

      is(AluOp.BLTU) {
        when(io.in_a < io.in_b){
          
          val bImm13 = Cat(
            io.raw_instruction_bits(31),      
            io.raw_instruction_bits(7),        
            io.raw_instruction_bits(30, 25),  
            io.raw_instruction_bits(11, 8),   
            0.U(1.W)        
          )

          val bOffset32  = Cat(Fill(19, io.raw_instruction_bits(31)), bImm13)
          val branchTarget = io.pc_current + bOffset32

          io.write_pc_address := branchTarget
        }
      }

      is(AluOp.BGEU) {
        when(io.in_a >= io.in_b){
          
          val bImm13 = Cat(
            io.raw_instruction_bits(31),       
            io.raw_instruction_bits(7),        
            io.raw_instruction_bits(30, 25),   
            io.raw_instruction_bits(11, 8),    
            0.U(1.W)      
          )

          val bOffset32  = Cat(Fill(19, io.raw_instruction_bits(31)), bImm13)
          val branchTarget = io.pc_current + bOffset32

          io.write_pc_address := branchTarget
        }
      }
  }
}
