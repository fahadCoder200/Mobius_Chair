import chisel3._
import chisel3.util._

// Define the TAG Storage (Stores valid bit, dirty bit, and address tag)
class DataTagEntry extends Bundle {
  val valid = Bool()
  val dirty = Bool()       // Tracks whether this line was modified by a store
  val tag   = UInt(17.W)   // Remaining bits of a 32-bit address
}

class DataCache extends Module {
  // Constants for a 32KB cache with 64-byte cache lines
  val cacheSizeKB   = 32
  val lineSizeBits  = 512               // 64 bytes per cache line
  val lineSizeBytes = lineSizeBits / 8  // 64 bytes
  val wordsPerLine  = lineSizeBytes / 4 // 16 words (32-bit each)
  val numLines      = (cacheSizeKB * 1024 * 8) / lineSizeBits // 512 lines

  val io = IO(new Bundle {
    val address     = Input(UInt(32.W))
    val writeEnable = Input(Bool())          // true for SB/SH/SW, false for loads
    val writeData   = Input(UInt(32.W))      // Single 32-bit word from rs2
    val writeMask   = Input(Vec(4, Bool()))  // 4-bit byte enable for SB/SH/SW
    val dataRead    = Output(UInt(32.W))     // Single 32-bit word returned on load
    val hit         = Output(Bool())         // Whether cache had the line requested
    val dirty       = Output(Bool())         // Tells if a previous load already updated the data originally from RAM/L2
  })

  val tagArray = SyncReadMem(numLines, new DataTagEntry)

  // Stored as 64 individual bytes internally so we can mask any 1, 2, or 4 bytes cleanly
  val dataArray = SyncReadMem(numLines, Vec(lineSizeBytes, UInt(8.W)), SyncReadMem.ReadFirst)

  // Cache Addressing Logic (Slicing the incoming 32-bit memory address)
  val wordOffset = io.address(5, 2)    // 4 bits: selects which of the 16 words in the 64B line
  val index      = io.address(14, 6)   // 9 bits: selects 1 of 512 lines (2^9 = 512)
  val tag        = io.address(31, 15)  // 17 bits: unique tag

  // Read Tag & Data (appear on the following cycle)
  val fetchedTag  = tagArray.read(index, !io.writeEnable) // we NOT the writeEnable because the syntax of read() is (index, enable) and we can read only when enable is true, so the reverse of our boolean flag writeEnable
  val fetchedData = dataArray.read(index, !io.writeEnable)

  // Write Path: Map the 32-bit word and 4-bit mask into the right lane of the 64-byte line
  when(io.writeEnable) {
    val writeVec  = WireDefault(VecInit(Seq.fill(lineSizeBytes)(0.U(8.W))))
    val byteMask  = WireDefault(VecInit(Seq.fill(lineSizeBytes)(false.B)))
    val inputBytes = io.writeData.asTypeOf(Vec(4, UInt(8.W))) // slices the 32-bit word into 4 parts of 8-bits

    for (w <- 0 until wordsPerLine) {
      when(wordOffset === w.U) { // selects the byte(32-bit word) from the 16 words in the 64-byte cache-line
        for (b <- 0 until 4) { 
          writeVec(w * 4 + b) := inputBytes(b) // selects the specific bytes inside the cache line, where b represents the bytes numbered from 0 to 63
          byteMask(w * 4 + b) := io.writeMask(b) // This changes the byte-masks of the new masks to write them according to them input provided
        }
      }
    }

    dataArray.write(index, writeVec, byteMask) // This writes to the words only whose byteMask is true and leaves the other 0s in which byteMask is false

    val newTag = Wire(new DataTagEntry)
    newTag.valid := true.B
    newTag.dirty := true.B // To tell for later that data is modified
    newTag.tag   := tag
    tagArray.write(index, newTag)
  }

  // Hit | Miss Evaluation (Happens on the following cycle)
  val reqTagReg        = RegNext(tag)
  val reqWordOffsetReg = RegNext(wordOffset)

  io.hit   := fetchedTag.valid && (fetchedTag.tag === reqTagReg)
  io.dirty := fetchedTag.dirty 

  // Slice out the requested 32-bit word from the 64-byte fetched line
  val words = fetchedData.asTypeOf(Vec(wordsPerLine, UInt(32.W)))
  io.dataRead := words(reqWordOffsetReg)
}
