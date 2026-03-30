package rvtng.neovec

import chisel3._

object VecOPCode {
    val ADD = 0b000000.U
    val SUB = 0b000001.U
    val MUL = 0b000010.U
    val MAX = 0b000100.U
    val MIN = 0b000101.U
}

object VecExtCode {
    val ELEMWISE = 0b0000000.U
    val CONVERT  = 0b0000001.U
    val SFU      = 0b0000010.U
    val REDUCE   = 0b0000011.U
    val POOL     = 0b0000100.U
}

object RVTDataType {
    val FP32      = 0b000000.U
    val BF16      = 0b000010.U
    val FP16      = 0b000011.U
    val FP8E4M3   = 0b000100.U
    val FP8E5M2   = 0b000101.U
    val MXFP8E4M3 = 0b000110.U
    val MXFP8E5M2 = 0b000111.U

    val S32 = 0b010000.U
    val U32 = 0b010001.U
    val S16 = 0b010010.U
    val U16 = 0b010011.U
    val S8  = 0b010100.U
    val U8  = 0b010101.U
}
