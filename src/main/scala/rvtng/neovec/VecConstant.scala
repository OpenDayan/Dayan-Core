package rvtng.neovec

import chisel3._

object PaddingType extends ChiselEnum {
    val MaxFlt32, MinFlt32, MaxS32, MinS32, MaxU32, Zero = Value
}

object VecGroupCode {
    val CVT = 0.U
    val MINMAX = 1.U
    val ADDSUB = 2.U
    val MUL = 3.U
    val SFU = 4.U
}

object VecOPCode {
    val ADD = 0b000000.U(6.W)
    val SUB = 0b000001.U(6.W)
    val MUL = 0b000010.U(6.W)
    val MAX = 0b000100.U(6.W)
    val MIN = 0b000101.U(6.W)
}

object VecExtCode {
    val ELEMWISE = 0b0000.U(4.W)
    val CONVERT  = 0b0001.U(4.W)
    val SFU      = 0b0010.U(4.W)
    val REDUCE   = 0b0011.U(4.W)
    val POOL     = 0b0100.U(4.W)
}

object RVTDataType {
    val FP32      = 0b000000.U(6.W)
    val BF16      = 0b000010.U(6.W)
    val FP16      = 0b000011.U(6.W)
    val FP8E4M3   = 0b000100.U(6.W)
    val FP8E5M2   = 0b000101.U(6.W)
    val MXFP8E4M3 = 0b000110.U(6.W)
    val MXFP8E5M2 = 0b000111.U(6.W)

    val S32 = 0b010000.U(6.W)
    val U32 = 0b010001.U(6.W)
    val S16 = 0b010010.U(6.W)
    val U16 = 0b010011.U(6.W)
    val S8  = 0b010100.U(6.W)
    val U8  = 0b010101.U(6.W)
    val S4  = 0b011000.U(6.W)
    val U4  = 0b011001.U(6.W)
}

object RVTRondingMode {
    val ROUND_NEAR_EVEN   = 0b000.U(3.W)
    val ROUND_MINMAG      = 0b001.U(3.W)
    val ROUND_MIN         = 0b010.U(3.W)
    val ROUND_MAX         = 0b011.U(3.W)
    val ROUND_NEAR_MAXMAG = 0b100.U(3.W)
    val ROUND_ODD         = 0b110.U(3.W)
}
