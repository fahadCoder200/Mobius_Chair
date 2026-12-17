import chisel3._
import chisel3.util._
import _root_.circt.stage.ChiselStage


class MainCore extends Module {
  val io = IO(new Bundle {
    val outResult   = Output(UInt(32.W))
  })

 // Initialize Program Counter
  val pc = Module(new PC())

  pc.io.stall := false.B

  // Drive the electrical signal with a fixed initial input
  pc.io.input_address := 0.U(32.W)

  val L1_instruction_cache = Module(new InstructionCache())

  // read the instruction address from the PC current address
  L1_instruction_cache.io.readAddress := pc.io.output_value_pc

  // now use the fetched instruction from the L1 instruction cache
  val instruction = L1_instruction_cache.io.dataRead

  // Instantiate units
  val regFile = Module(new RegisterFile())

  regFile.io.rd_data  := 0.U  // Every input must be driven by an electrical signal 
  regFile.io.write_en := false.B

  val alu = Module(new Alu())


  // Give ALU the current PC value
  alu.io.pc_current := pc.io.output_value_pc

  // Also pass the instruction
  alu.io.raw_instruction_bits := instruction

  // Extracting addresses to get the exact registers
  val rd     = instruction(11, 7)
  val rs1    = instruction(19, 15)

  // ROUTE TO REGFILE READ PORT
  regFile.io.rs1_addr := rs1
    
  regFile.io.rd_addr  := rd

  // GENERATE CONTROL SIGNALS FOR ALU
  val decoder = Module(new Decoder())

  decoder.io.instructionToDecode := instruction

  // Checking if the instruction for the immediate
  when(decoder.io.useImm === false.B){
    val rs2 = instruction(24, 20)
    regFile.io.rs2_addr := rs2
    alu.io.in_b := regFile.io.rs2_data


  } .otherwise {
    val rs2 = instruction(31, 20)
    regFile.io.rs2_addr := "b00000".U
    alu.io.in_b := instruction(31, 20)
  }

  alu.io.in_a := regFile.io.rs1_data // Wire RegFile output directly to ALU input
  alu.io.ctrl := decoder.io.outputForCore           // Drive control wire bundle into ALU

  // When ALU wants to write to PC, like in JAL instruction
  when((alu.io.write_pc_address =/= 0.U(32.W)) && (alu.io.write_register === true.B)){

    regFile.io.write_en := true.B

    regFile.io.rd_data := alu.io.result

    pc.io.input_address := alu.io.write_pc_address
  } 
  .elsewhen(alu.io.write_pc_address =/= 0.U(32.W)) {
    pc.io.input_address := alu.io.write_pc_address
  }

  // Drive Core Output
  io.outResult := alu.io.result
}

object Main {
  def main(args: Array[String]): Unit = {
    ChiselStage.emitSystemVerilogFile(
      new MainCore(),
      Array("--target-dir", "generated")
    )
  }
}