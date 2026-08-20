package rvtng.flexvec
import hardfloat._
import hardfloat.consts._
import rvtng.sfu.SpecialFunctionUnit
 import rvtng.neovec.cvt._
import _root_.circt.stage.ChiselStage
import chisel3._
import chisel3.experimental.hierarchy.{Definition, Instance, instantiable, public}
import chisel3.util._
class VecALUCmd(params: VecParams) extends Bundle {
    private val addrWidth =
      params.log2MaxThreadCount + params.log2VecRegCount

    val group   = UInt(3.W)
    val groupOp = UInt(4.W)
    val rm      = UInt(3.W)
    val imm     = UInt(5.W)
    val dstAddr = UInt(addrWidth.W)
  }
class VecALUReq(params: VecParams) extends Bundle {
    val cmd = new VecALUCmd(params)
    val vrs1Data = Vec(params.subRegLaneWidth, UInt(32.W))
    val vrs2Data = Vec(params.subRegLaneWidth, UInt(32.W))
    // mux 使用的16-bit标量掩码
    val scalarMask = UInt(params.subRegLaneWidth.W)
  }
object FlexVecALUGroup {
    val MuxMinMaxCompareId = 0
    val FPAddSubId         = 1
    val MultiplyId         = 2
    val IntegerId          = 3
    val SFUId              = 4
    val ConvertId          = 5

    val MuxMinMaxCompare = MuxMinMaxCompareId.U(3.W)
    val FPAddSub         = FPAddSubId.U(3.W)
    val Multiply         = MultiplyId.U(3.W)
    val Integer          = IntegerId.U(3.W)
    val SFU              = SFUId.U(3.W)
    val Convert          = ConvertId.U(3.W)

  }
  object MuxMinMaxCompareOp {
    val Mux2        = 0.U(4.W)
    val IntCmp      = 1.U(4.W)
    val FloatCmp    = 2.U(4.W)
    val IntMaxMin   = 3.U(4.W)
    val FloatMaxMin = 4.U(4.W)
  }
  object FPAddSubGroupOp {
    val Add = 0.U(4.W)
    val Sub = 1.U(4.W)
  }
  object MultiplyGroupOp {
    val FP32Mul   = 0.U(4.W)
    val UIntMul24 = 1.U(4.W)
    val IntMul24  = 2.U(4.W)
  }

  object IntegerGroupOp {
    val VvRol     = 0.U(4.W)
    val VvSll     = 1.U(4.W)
    val VvSra     = 2.U(4.W)
    val VvSrl     = 3.U(4.W)
    val VvAdd     = 4.U(4.W)
    val VvSub     = 5.U(4.W)
    val VvBitwise = 6.U(4.W)
    val VSll      = 7.U(4.W)
    val VSra      = 8.U(4.W)
    val VSrl      = 9.U(4.W)
  }
  object SFUGroupOp {
    val Log2  = 0.U(4.W)
    val Exp2  = 1.U(4.W)
    val Sin   = 2.U(4.W)
    val Cos   = 3.U(4.W)
    val RSqrt = 4.U(4.W)
    val Rcp   = 5.U(4.W)
    val Tanh  = 6.U(4.W)
    val Sqrt  = 7.U(4.W)
  }
  object ConvertGroupOp {
    val S32ToFP32   = 0.U(4.W)
    val FP32ToS32   = 1.U(4.W)
    val FP16ToFP32  = 2.U(4.W)
    val BF16ToFP32  = 3.U(4.W)
    val FP32ToFP16  = 4.U(4.W)
    val FP32ToBF16  = 5.U(4.W)
    val BF16ToMXFP8 = 6.U(4.W)
    val BF16ToNVFP4 = 7.U(4.W)
  }

@instantiable
class SharedMulCore(params: VecParams) extends Module{
  val io = IO(new Bundle {
      val valid = Input(Bool())
      val isFP32 = Input(Bool())
      val isSignedMul24 = Input(Bool())
      val a = Input(UInt(32.W))
      val b = Input(UInt(32.W))
      val rm = Input(UInt(3.W))

      val outValid = Output(Bool())
      val result = Output(UInt(32.W))
    })
  val inputRawA = rawFloatFromFN(8, 24, io.a)
  val inputRawB = rawFloatFromFN(8, 24, io.b)
  val inputIntMulA = Cat(
    0.U(1.W),
    Mux(io.isSignedMul24 && io.a(23), -io.a(23, 0), io.a(23, 0))
  )
  val inputIntMulB = Cat(
    0.U(1.W),
    Mux(io.isSignedMul24 && io.b(23), -io.b(23, 0), io.b(23, 0))
  )
  val inputSharedA = Mux(io.isFP32, inputRawA.sig, inputIntMulA)
  val inputSharedB = Mux(io.isFP32, inputRawB.sig, inputIntMulB)

  val s1Valid = RegNext(io.valid, false.B)
  val s1IsFP32 = RegEnable(io.isFP32, io.valid)
  val s1Rm = RegEnable(io.rm, io.valid)
  val s1RawA = RegEnable(inputRawA, io.valid)
  val s1RawB = RegEnable(inputRawB, io.valid)
  val s1SharedA = RegEnable(inputSharedA, io.valid)
  val s1SharedB = RegEnable(inputSharedB, io.valid)
  val s1IntNegative = RegEnable(
    io.isSignedMul24 && (io.a(23) ^ io.b(23)),
    io.valid
  )

  val sharedProduct = s1SharedA * s1SharedB

  val s2Valid = RegNext(s1Valid, false.B)
  val s2IsFP32 = RegEnable(s1IsFP32, s1Valid)
  val s2IntNegative = RegEnable(
    s1IntNegative,
    s1Valid && !s1IsFP32
  )
  val s2Rm = RegEnable(s1Rm, s1Valid)

  val s2IntMagnitude = RegEnable(sharedProduct(31, 0), s1Valid && !s1IsFP32)
  val s2IntResult = Mux(s2IntNegative, -s2IntMagnitude, s2IntMagnitude)
  val s2CommonSigOut = RegEnable(sharedProduct(47, 0), s1Valid && s1IsFP32)


  val notSigNaN_invalidExc = (s1RawA.isInf && s1RawB.isZero) || (s1RawA.isZero && s1RawB.isInf)
  val notNaN_isInfOut = s1RawA.isInf || s1RawB.isInf
  val notNaN_isZeroOut = s1RawA.isZero || s1RawB.isZero
  val notNaN_signOut = s1RawA.sign ^ s1RawB.sign
  val common_sExpOut = s1RawA.sExp + s1RawB.sExp - (1 << 8).S
  val isNaN = s1RawA.isNaN || s1RawB.isNaN
  val invalidExc = isSigNaNRawFloat(s1RawA) || isSigNaNRawFloat(s1RawB) || notSigNaN_invalidExc

  val s2InvalidExc = RegEnable(invalidExc, s1Valid && s1IsFP32)
  val s2IsInf = RegEnable(notNaN_isInfOut, s1Valid && s1IsFP32)
  val s2IsZero = RegEnable(notNaN_isZeroOut, s1Valid && s1IsFP32)
  val s2Sign = RegEnable(notNaN_signOut, s1Valid && s1IsFP32)
  val s2SExp = RegEnable(common_sExpOut, s1Valid && s1IsFP32)
  val s2IsNaN = RegEnable(isNaN, s1Valid && s1IsFP32)

  val rawOut = Wire(new RawFloat(8, 26))
  rawOut.isInf := s2IsInf
  rawOut.isZero := s2IsZero
  rawOut.sExp := s2SExp
  rawOut.isNaN := s2IsNaN
  rawOut.sign := s2Sign
  rawOut.sig := Cat(s2CommonSigOut >> 22, s2CommonSigOut(21, 0).orR)


  val rounder = Module(new RoundRawFNToRecFN(8, 24, 0))
  rounder.io.in := rawOut
  rounder.io.invalidExc := s2InvalidExc
  rounder.io.infiniteExc := false.B
  rounder.io.roundingMode := s2Rm
  rounder.io.detectTininess := false.B

  val fpResult = fNFromRecFN(8, 24, rounder.io.out)

  io.outValid := s2Valid
  io.result := Mux(s2IsFP32, fpResult, s2IntResult)
}

@instantiable
class MuxMinMaxCompareGroup(params: VecParams) extends Module {
  @public val io = IO(new Bundle {
    val req = Flipped(Valid(new VecALUReq(params)))
    val resp = Valid(new SubRegfileWriteReq(params))
    val scalarResult = Valid(UInt(params.subRegLaneWidth.W))
  })
  private val ratio = params.muxMinMaxRatio
  private val unitCount = params.subRegLaneWidth / ratio
  private val slotWidth = math.max(1, log2Ceil(ratio))
  private val laneIdxWidth = log2Ceil(params.subRegLaneWidth)
  private def laneIdx(unit: Int, slot: UInt): UInt = {
    val idx = Wire(UInt(laneIdxWidth.W))
    val slotExt = Wire(UInt(laneIdxWidth.W))
    slotExt := slot
    idx := (unit * ratio).U(laneIdxWidth.W) + slotExt
    idx
  }
  private def compareValues(a: UInt, b: UInt, isFloat: Bool): (Bool, Bool, Bool) = {
    // Map signed integers and ordered IEEE-754 values to monotonic unsigned keys.
    // NaNs and the two zero encodings are handled explicitly below.
    val signMask = "h80000000".U(32.W)
    val aKey = Mux(isFloat && a(31), ~a, a ^ signMask)
    val bKey = Mux(isFloat && b(31), ~b, b ^ signMask)

    val aIsNaN = a(30, 23).andR && a(22, 0).orR
    val bIsNaN = b(30, 23).andR && b(22, 0).orR
    val ordered = !isFloat || (!aIsNaN && !bIsNaN)
    val bothZeros = isFloat && !a(30, 0).orR && !b(30, 0).orR
    val equal = ordered && ((a === b) || bothZeros)
    val less = ordered && !bothZeros && (aKey < bKey)
    val greater = ordered && !less && !equal
    (less, equal, greater)
  }
  val slot = RegInit(0.U(slotWidth.W))
  //输入寄存
  val regReq = RegInit(0.U.asTypeOf(Valid(new VecALUReq(params))))
  //输出
  val regResp = RegInit(0.U.asTypeOf(Valid(new SubRegfileWriteReq(params))))
  // val regScalarResult = RegInit(0.U.asTypeOf(Valid(UInt(params.subRegLaneWidth.W))))
  val regScalarResultBits = RegInit(VecInit(Seq.fill(params.subRegLaneWidth)(false.B)))
  val regScalarResultValid = RegInit(false.B)
  val regLaneSelect = Reg(Vec(params.subRegLaneWidth, Bool()))
  val regLaneResultSelectB = Reg(Vec(params.subRegLaneWidth, Bool()))
  val regIsCmp = Reg(Bool())
  val regWritesVector = Reg(Bool())
  // val lastLaunchSlot = slot === (ratio - 1).U
  val lastLaunchSlot = slot === (ratio - 1).U
  val canAccept = !regReq.valid || lastLaunchSlot
  // val launchActive = RegInit(false.B)

  val reqIsCmp =
    (io.req.bits.cmd.groupOp === MuxMinMaxCompareOp.IntCmp) ||
    (io.req.bits.cmd.groupOp === MuxMinMaxCompareOp.FloatCmp)
  val reqIsMaxMin =
    (io.req.bits.cmd.groupOp === MuxMinMaxCompareOp.IntMaxMin) ||
    (io.req.bits.cmd.groupOp === MuxMinMaxCompareOp.FloatMaxMin)
  val reqIsFloat =
    (io.req.bits.cmd.groupOp === MuxMinMaxCompareOp.FloatCmp) ||
    (io.req.bits.cmd.groupOp === MuxMinMaxCompareOp.FloatMaxMin)
  val reqIsMux = io.req.bits.cmd.groupOp === MuxMinMaxCompareOp.Mux2
  val reqLess =
    (reqIsMaxMin && !io.req.bits.cmd.imm(0)) ||
    (reqIsCmp && io.req.bits.cmd.imm(2))
  val reqEqual = reqIsCmp && io.req.bits.cmd.imm(1)
  val reqGreater =
    (reqIsMaxMin && io.req.bits.cmd.imm(0)) ||
    (reqIsCmp && io.req.bits.cmd.imm(0))
  val reqLaneSelect = Wire(Vec(params.subRegLaneWidth, Bool()))
  val reqLaneResultSelectB = Wire(Vec(params.subRegLaneWidth, Bool()))
  for (lane <- 0 until params.subRegLaneWidth) {
    val (rawLess, rawEqual, rawGreater) = compareValues(
      io.req.bits.vrs1Data(lane),
      io.req.bits.vrs2Data(lane),
      reqIsFloat
    )
    reqLaneSelect(lane) :=
      (reqLess && rawLess) ||
      (reqEqual && rawEqual) ||
      (reqGreater && rawGreater)
    reqLaneResultSelectB(lane) := Mux(
      reqIsMaxMin,
      !reqLaneSelect(lane),
      io.req.bits.scalarMask(lane)
    )
  }

  when(io.req.valid) {
    assert(canAccept, "Group0 received request while busy")
    regReq.bits := io.req.bits
    regReq.valid := true.B
    regLaneSelect := reqLaneSelect
    regLaneResultSelectB := reqLaneResultSelectB
    regIsCmp := reqIsCmp
    regWritesVector := reqIsMux || reqIsMaxMin
    slot := 0.U
  }.elsewhen(regReq.valid) {
    when(lastLaunchSlot) {
      regReq.valid := false.B
    }.otherwise {
      slot := slot + 1.U
    }
  }

  // 计算单元输入
  val launchValid = regReq.valid
  val launchSlot = slot
  val launchLast = launchValid && lastLaunchSlot

  //unit 返回端 不是最终返回端
  val returnValid = launchValid
  val returnSlot = launchSlot
  val returnLast = launchLast

  val launchVrs1 = Wire(Vec(unitCount, UInt(32.W)))
  val launchVrs2 = Wire(Vec(unitCount, UInt(32.W)))
  for (unit <- 0 until unitCount) {
    launchVrs1(unit) := Mux1H(
      (0 until ratio).map { s =>
        (launchSlot === s.U) -> regReq.bits.vrs1Data(unit * ratio + s)
      }
    )
    launchVrs2(unit) := Mux1H(
      (0 until ratio).map { s =>
        (launchSlot === s.U) -> regReq.bits.vrs2Data(unit * ratio + s)
      }
    )
  }

  for (unit <- 0 until unitCount){
    val launchLane = laneIdx(unit, launchSlot)
    val returnLane = laneIdx(unit, returnSlot)
    val a = launchVrs1(unit)
    val b = launchVrs2(unit)
    val laneSelect = regLaneSelect(launchLane)
    
    val laneResult = Mux(regLaneResultSelectB(launchLane), b, a)
    when(returnValid) {
      regResp.bits.data(returnLane) := laneResult
      regScalarResultBits(returnLane) := laneSelect
    }
    
  }

  regResp.valid := false.B
  regScalarResultValid := false.B
  val returnComplete = returnValid && returnLast
  when(returnComplete) {
    when(regIsCmp) {
      regScalarResultValid := true.B
    }.elsewhen(regWritesVector) {
      regResp.valid := true.B
      regResp.bits.addr := regReq.bits.cmd.dstAddr
    }
  }

  io.resp := regResp
  io.scalarResult.valid := regScalarResultValid
  io.scalarResult.bits := regScalarResultBits.asUInt

}

@instantiable
class FPAddSubGroup(params: VecParams) extends Module {
    @public val io = IO(new Bundle {
      val req = Flipped(Valid(new VecALUReq(params)))
      val resp = Valid(new SubRegfileWriteReq(params))
    })

    private val ratio = params.fpAddSubRatio
    private val unitCount = params.subRegLaneWidth / ratio
    private val slotWidth = math.max(1, log2Ceil(ratio))
    private val laneIdxWidth = log2Ceil(params.subRegLaneWidth)
    private def laneIdx(unit: Int, slot: UInt): UInt = {
      val idx = Wire(UInt(laneIdxWidth.W))
      val slotExt = Wire(UInt(laneIdxWidth.W))
      slotExt := slot
      idx := (unit * ratio).U(laneIdxWidth.W) + slotExt
      idx
    }

    val slot = RegInit(0.U(slotWidth.W))

    val regReq = RegInit(0.U.asTypeOf(Valid(new VecALUReq(params))))
    val regResp = RegInit(0.U.asTypeOf(Valid(new SubRegfileWriteReq(params))))

    // regReq.valid := io.req.valid
    val lastLaunchSlot = slot === (ratio - 1).U
    val canAccept = !regReq.valid || lastLaunchSlot
    when(io.req.valid) {
      assert(canAccept, "Group1 received request while busy")
      regReq.bits := io.req.bits
      regReq.valid := true.B
      slot := 0.U
    }.elsewhen(regReq.valid) {
      when(lastLaunchSlot) {
        regReq.valid := false.B
      }.otherwise {
        slot := slot + 1.U
      }
    }
    val isAdd = regReq.bits.cmd.groupOp === FPAddSubGroupOp.Add
    val isSub = regReq.bits.cmd.groupOp === FPAddSubGroupOp.Sub
    val opValid = isAdd || isSub

    val launchValid = regReq.valid && opValid
    val launchSlot = slot
    val launchLast = launchValid && lastLaunchSlot

    val s1Valid = RegNext(launchValid, false.B)
    val s1Slot = RegEnable(launchSlot, launchValid)
    val s1Last = RegEnable(launchLast, launchValid)
    val s1Sub = RegEnable(isSub, launchValid)
    val s1Rm = RegEnable(regReq.bits.cmd.rm, launchValid)
    val s1DstAddr = RegEnable(regReq.bits.cmd.dstAddr, launchValid)

    val s2Valid = RegNext(s1Valid, false.B)
    val s2Slot = RegEnable(s1Slot, s1Valid)
    val s2Last = RegEnable(s1Last, s1Valid)
    val s2DstAddr = RegEnable(s1DstAddr, s1Valid)
    val s2Rm = RegEnable(s1Rm, s1Valid)

    val returnValid = s2Valid
    val returnSlot = s2Slot
    val returnLast = s2Last
    val returnAddr = s2DstAddr

    val launchVrs1 = Wire(Vec(unitCount, UInt(32.W)))
    val launchVrs2 = Wire(Vec(unitCount, UInt(32.W)))
    for (unit <- 0 until unitCount) {
      launchVrs1(unit) := Mux1H(
        (0 until ratio).map { s =>
          (launchSlot === s.U) -> regReq.bits.vrs1Data(unit * ratio + s)
        }
      )
      launchVrs2(unit) := Mux1H(
        (0 until ratio).map { s =>
          (launchSlot === s.U) -> regReq.bits.vrs2Data(unit * ratio + s)
        }
      )
    }
    for (unit <- 0 until unitCount) {
      val launchLane = laneIdx(unit, launchSlot)
      val s1A = RegEnable(
        rawFloatFromFN(8, 24, launchVrs1(unit)),
        launchValid
      )

      val s1B = RegEnable(
        rawFloatFromFN(8, 24, launchVrs2(unit)),
        launchValid
      )

      val adder = Module(new AddRawFN(8, 24))
      adder.io.subOp := s1Sub
      adder.io.a := s1A
      adder.io.b := s1B
      adder.io.roundingMode := s1Rm


      
      val s2RawOut = RegEnable(adder.io.rawOut, s1Valid)
      val s2InvalidExc = RegEnable(adder.io.invalidExc, s1Valid)

      val rounder = Module(new RoundRawFNToRecFN(8, 24, 0))

      rounder.io.invalidExc := s2InvalidExc
      rounder.io.infiniteExc := false.B
      rounder.io.in := s2RawOut
      rounder.io.roundingMode := s2Rm
      rounder.io.detectTininess := false.B

      val returnLane = laneIdx(unit, returnSlot)
      val unitResult = fNFromRecFN(8, 24, rounder.io.out)
      // roundedResult(lane) := fNFromRecFN(8, 24, rounder.io.out)
       when(returnValid) {
        regResp.bits.data(returnLane) := unitResult
      }
  }

  regResp.valid := false.B
  when(returnValid && returnLast) {
    regResp.valid := true.B
    regResp.bits.addr := returnAddr
  }
  io.resp := regResp
}
@instantiable
class MultiplyGroup(params: VecParams) extends Module {
    @public val io = IO(new Bundle {
      val req = Flipped(Valid(new VecALUReq(params)))
      val resp = Valid(new SubRegfileWriteReq(params))
    })
    private val ratio = params.multiplyRatio
    private val unitCount = params.subRegLaneWidth / ratio
    private val slotWidth = math.max(1, log2Ceil(ratio))
    private val laneIdxWidth = log2Ceil(params.subRegLaneWidth)
    private def laneIdx(unit: Int, slot: UInt): UInt = {
      val idx = Wire(UInt(laneIdxWidth.W))
      val slotExt = Wire(UInt(laneIdxWidth.W))
      slotExt := slot
      idx := (unit * ratio).U(laneIdxWidth.W) + slotExt
      idx
    }
    

    

    val regReq = RegInit(0.U.asTypeOf(Valid(new VecALUReq(params))))
    val regResp = RegInit(0.U.asTypeOf(Valid(new SubRegfileWriteReq(params))))

    val slot = RegInit(0.U(slotWidth.W))
    val lastLaunchSlot = slot === (ratio - 1).U
    val canAccept = !regReq.valid || lastLaunchSlot

    val isFP32Mul = regReq.bits.cmd.groupOp === MultiplyGroupOp.FP32Mul
    val isUIntMul24 = regReq.bits.cmd.groupOp === MultiplyGroupOp.UIntMul24
    val isIntMul24 = regReq.bits.cmd.groupOp === MultiplyGroupOp.IntMul24
    val opValid = isFP32Mul || isUIntMul24 || isIntMul24

    val launchValid = regReq.valid  && opValid
    val launchSlot = slot
    val launchLast = launchValid && lastLaunchSlot

    when(io.req.valid) {
      assert(canAccept, "Group2 received request while busy")
      regReq.bits := io.req.bits
      regReq.valid := true.B
      slot := 0.U
    }.elsewhen(regReq.valid) {
      when(lastLaunchSlot) {
        regReq.valid := false.B
      }.otherwise {
        slot := slot + 1.U
      }
    }
    

    val mulValidS1 = RegNext(launchValid, false.B)
    val mulSlotS1 = RegEnable(launchSlot, launchValid)
    val mulLastS1 = RegEnable(launchLast, launchValid)
    val mulAddrS1 = RegEnable(regReq.bits.cmd.dstAddr, launchValid)

    val mulValidS2 = RegNext(mulValidS1, false.B)
    val mulSlotS2 = RegEnable(mulSlotS1, mulValidS1)
    val mulLastS2 = RegEnable(mulLastS1, mulValidS1)
    val mulAddrS2 = RegEnable(mulAddrS1, mulValidS1)

    val returnValid = mulValidS2
    val returnSlot = mulSlotS2
    val returnLast = mulLastS2
    val returnAddr = mulAddrS2

    val launchVrs1 = Wire(Vec(unitCount, UInt(32.W)))
    val launchVrs2 = Wire(Vec(unitCount, UInt(32.W)))
    for (unit <- 0 until unitCount) {
      launchVrs1(unit) := Mux1H(
        (0 until ratio).map { s =>
          (launchSlot === s.U) -> regReq.bits.vrs1Data(unit * ratio + s)
        }
      )
      launchVrs2(unit) := Mux1H(
        (0 until ratio).map { s =>
          (launchSlot === s.U) -> regReq.bits.vrs2Data(unit * ratio + s)
        }
      )
    }
    for (unit <- 0 until unitCount) {
      val core = Module(new SharedMulCore(params))

      core.io.valid := launchValid
      core.io.isFP32 := isFP32Mul
      core.io.isSignedMul24 := isIntMul24
      core.io.a := launchVrs1(unit)
      core.io.b := launchVrs2(unit)
      core.io.rm := regReq.bits.cmd.rm

      val returnLane = laneIdx(unit, returnSlot)

      when(returnValid) {
        assert(core.io.outValid, "SharedMulCore outValid mismatch")
        regResp.bits.data(returnLane) := core.io.result
      }

      when(core.io.outValid) {
        assert(returnValid, "MultiplyGroup returnValid mismatch")
      }
    }


    
    regResp.valid := false.B

    when(returnValid && returnLast) {
      regResp.valid := true.B
      regResp.bits.addr := returnAddr
    }



    io.resp := regResp
}

@instantiable
class IntegerGroup(params: VecParams) extends Module {
  @public val io = IO(new Bundle {
    val req = Flipped(Valid(new VecALUReq(params)))
    val resp = Valid(new SubRegfileWriteReq(params))
  })
    
  private val ratio = params.integerRatio
  private val unitCount = params.subRegLaneWidth / ratio
  private val slotWidth = math.max(1, log2Ceil(ratio))
  private val laneIdxWidth = log2Ceil(params.subRegLaneWidth)
  private def laneIdx(unit: Int, slot: UInt): UInt = {
    val idx = Wire(UInt(laneIdxWidth.W))
    val slotExt = Wire(UInt(laneIdxWidth.W))
    slotExt := slot
    idx := (unit * ratio).U(laneIdxWidth.W) + slotExt
    idx
  }
  val slot = RegInit(0.U(slotWidth.W))
  //输入寄存
  val regReq = RegInit(0.U.asTypeOf(Valid(new VecALUReq(params))))
  //输出
  val regResp = RegInit(0.U.asTypeOf(Valid(new SubRegfileWriteReq(params))))

  val lastLaunchSlot = slot === (ratio - 1).U
  val canAccept = !regReq.valid || lastLaunchSlot

  // regReq.valid := io.req.valid
  //第一拍进行数据寄存 上游保证 regReq.valid 期间绝对没有请求
  when(io.req.valid) {
    assert(canAccept, "Group3 received request while busy")
    regReq.bits := io.req.bits
    regReq.valid := true.B
    slot := 0.U
  }.elsewhen(regReq.valid) {
    when(lastLaunchSlot) {
      regReq.valid := false.B
    }.otherwise {
      slot := slot + 1.U
    }
  }
  val opValid =
    regReq.bits.cmd.groupOp >= IntegerGroupOp.VvRol &&
    regReq.bits.cmd.groupOp <= IntegerGroupOp.VSrl
  // 计算单元输入
  val launchValid = regReq.valid && opValid
  val launchSlot = slot
  val launchLast = launchValid && lastLaunchSlot

  //unit 返回端 不是最终返回端
  val returnValid = launchValid
  val returnSlot = launchSlot
  val returnLast = launchLast


  
  val launchVrs1 = Wire(Vec(unitCount, UInt(32.W)))
  val launchVrs2 = Wire(Vec(unitCount, UInt(32.W)))
  for (unit <- 0 until unitCount) {
    launchVrs1(unit) := Mux1H(
      (0 until ratio).map { s =>
        (launchSlot === s.U) -> regReq.bits.vrs1Data(unit * ratio + s)
      }
    )
    launchVrs2(unit) := Mux1H(
      (0 until ratio).map { s =>
        (launchSlot === s.U) -> regReq.bits.vrs2Data(unit * ratio + s)
      }
    )
  }
  for (unit <- 0 until unitCount) {
    val launchLane = laneIdx(unit, launchSlot)
    val returnLane = laneIdx(unit, returnSlot)
    val a = launchVrs1(unit)
    val b = launchVrs2(unit)
    val vvShiftAmount = b(4, 0)
    val immShiftAmount = regReq.bits.cmd.imm
    val bitwiseBits = Wire(Vec(32, Bool()))

    for (bit <- 0 until 32) {
      bitwiseBits(bit) := MuxCase(false.B, Seq(
        (!a(bit) && !b(bit)) -> regReq.bits.cmd.imm(0),
        (!a(bit) &&  b(bit)) -> regReq.bits.cmd.imm(1),
        ( a(bit) && !b(bit)) -> regReq.bits.cmd.imm(2),
        ( a(bit) &&  b(bit)) -> regReq.bits.cmd.imm(3)
      ))
    }
    val laneResult = WireDefault(0.U(32.W))

    switch(regReq.bits.cmd.groupOp) {
      is(IntegerGroupOp.VvRol) {
        laneResult := a.rotateLeft(vvShiftAmount)
      }
      is(IntegerGroupOp.VvSll) {
        laneResult := a << vvShiftAmount
      }
      is(IntegerGroupOp.VvSra) {
        laneResult := (a.asSInt >> vvShiftAmount).asUInt
      }
      is(IntegerGroupOp.VvSrl) {
        laneResult := a >> vvShiftAmount
      }
      is(IntegerGroupOp.VvAdd) {
        laneResult := a + b
      }
      is(IntegerGroupOp.VvSub) {
        laneResult := a - b
      }
      is(IntegerGroupOp.VvBitwise) {
        laneResult := bitwiseBits.asUInt
      }
      is(IntegerGroupOp.VSll) {
        laneResult := a << immShiftAmount
      }
      is(IntegerGroupOp.VSra) {
        laneResult := (a.asSInt >> immShiftAmount).asUInt
      }
      is(IntegerGroupOp.VSrl) {
        laneResult := a >> immShiftAmount
      }
    }
    when(returnValid) {
      regResp.bits.data(returnLane) := laneResult
    }
  }

  regResp.valid := false.B

  when(returnValid && returnLast) {
    regResp.valid := true.B
    regResp.bits.addr := regReq.bits.cmd.dstAddr
  }


  io.resp := regResp
}
@instantiable
class SFUGroup(params: VecParams) extends Module {
    @public val io = IO(new Bundle {
      val req = Flipped(Valid(new VecALUReq(params)))
      val resp = Valid(new SubRegfileWriteReq(params))
    })
    
    val addrWidth = params.log2MaxThreadCount + params.log2VecRegCount

    private val ratio = params.sfuRatio
    private val unitCount = params.subRegLaneWidth / ratio
    private val slotWidth = math.max(1, log2Ceil(ratio))
    private val laneIdxWidth = log2Ceil(params.subRegLaneWidth)
    private def laneIdx(unit: Int, slot: UInt): UInt = {
      val idx = Wire(UInt(laneIdxWidth.W))
      val slotExt = Wire(UInt(laneIdxWidth.W))
      slotExt := slot
      idx := (unit * ratio).U(laneIdxWidth.W) + slotExt
      idx
    }
    val regReq = RegInit( 0.U.asTypeOf(Valid(new VecALUReq(params))))

    val regResp = RegInit(0.U.asTypeOf(Valid(new SubRegfileWriteReq(params))))
    val slot = RegInit(0.U(slotWidth.W))
    val lastLaunchSlot = slot === (ratio - 1).U
    val canAccept = !regReq.valid || lastLaunchSlot

    


    when(io.req.valid) {
      assert(canAccept, "Group4 received request while busy")
      regReq.bits := io.req.bits
      regReq.valid := true.B
      slot := 0.U
    }.elsewhen(regReq.valid) {
      when(lastLaunchSlot) {
        regReq.valid := false.B
      }.otherwise {
        slot := slot + 1.U
      }
    }

    val opValid = regReq.bits.cmd.groupOp <= SFUGroupOp.Sqrt
    when(regReq.valid) {
      assert(opValid, "Unsupported SFU operation")
    }
    val launchValid = regReq.valid  && opValid
    val launchSlot = slot
    val launchLast = launchValid && lastLaunchSlot
    val coreDef = Definition(new SpecialFunctionUnit())
    val cores = Seq.fill(unitCount) {
      Instance(coreDef)
    }
    val sfuLatency = rvtng.sfu.SFUConfig.totalLatency(singleCycle = false)
    val launchVrs1 = Wire(Vec(unitCount, UInt(32.W)))
    for (unit <- 0 until unitCount) {
      launchVrs1(unit) := Mux1H(
        (0 until ratio).map { s =>
          (launchSlot === s.U) -> regReq.bits.vrs1Data(unit * ratio + s)
        }
      )
    }
    for (unit <- 0 until unitCount) {
      val launchLane = laneIdx(unit, launchSlot)
      cores(unit).io.opcode := regReq.bits.cmd.groupOp(2, 0)
      cores(unit).io.input := launchVrs1(unit)
      cores(unit).io.valid_in := launchValid
      cores(unit).io.task_id := 0.U
    }
    val addrPipe = RegInit(VecInit(Seq.fill(sfuLatency)(0.U(addrWidth.W))))
    val validPipe = RegInit(VecInit(Seq.fill(sfuLatency)(false.B)))
    val slotPipe = RegInit(VecInit(Seq.fill(sfuLatency)(0.U(slotWidth.W))))
    val lastPipe = RegInit(VecInit(Seq.fill(sfuLatency)(false.B)))

    addrPipe(0) := regReq.bits.cmd.dstAddr
    validPipe(0) := launchValid
    slotPipe(0) := launchSlot
    lastPipe(0) := launchLast
    for (stage <- 1 until sfuLatency) {
      addrPipe(stage) := addrPipe(stage - 1)
      validPipe(stage) := validPipe(stage - 1)
      slotPipe(stage) := slotPipe(stage - 1)
      lastPipe(stage) := lastPipe(stage - 1)
    }

    val returnValid = validPipe(sfuLatency - 1)
    val returnAddr = addrPipe(sfuLatency - 1)
    val returnSlot = slotPipe(sfuLatency - 1)
    val returnLast = lastPipe(sfuLatency - 1)

    for (unit <- 0 until unitCount) {
      val returnLane = laneIdx(unit, returnSlot)

      when(returnValid) {
        regResp.bits.data(returnLane) := cores(unit).io.output
        assert(
          cores(unit).io.valid_out,
          "SFU result valid latency mismatch"
        )
      }
    }
    regResp.valid := false.B

    when(returnValid && returnLast) {
      regResp.valid := true.B
      regResp.bits.addr := returnAddr
    }

    io.resp := regResp


}
private[flexvec] class PipelinedConvertLane extends Module {
  val io = IO(new Bundle {
    val enable = Input(Bool())
    val in = Input(UInt(32.W))
    val mode = Input(UInt(3.W))
    val s32ToFP32 = Output(UInt(32.W))
    val fp32ToS32 = Output(UInt(32.W))
    val fp16ToFP32 = Output(UInt(32.W))
    val bf16ToFP32 = Output(UInt(32.W))
    val fp32ToFP16 = Output(UInt(16.W))
    val fp32ToBF16 = Output(UInt(16.W))
  })

  // Register the normalized/re-coded forms between input classification and
  // HardFloat rounding. This splits the conversion path without reducing the
  // one-lane-per-cycle launch rate.
  private val s32Raw = rawFloatFromIN(true.B, io.in)
  private val s32RawReg = Reg(new RawFloat(6, 32))
  private val fp32RecReg = Reg(Bits(33.W))
  private val fp16RecReg = Reg(Bits(17.W))
  private val inputReg = Reg(UInt(32.W))
  private val modeReg = Reg(UInt(3.W))

  when(io.enable) {
    s32RawReg := s32Raw
    fp32RecReg := recFNFromFN(8, 24, io.in)
    fp16RecReg := recFNFromFN(5, 11, io.in(15, 0))
    inputReg := io.in
    modeReg := io.mode
  }

  private val s32Round = Module(new RoundAnyRawFNToRecFN(
    6,
    32,
    8,
    24,
    flRoundOpt_sigMSBitAlwaysZero | flRoundOpt_neverUnderflows
  ))
  s32Round.io.invalidExc := false.B
  s32Round.io.infiniteExc := false.B
  s32Round.io.in := s32RawReg
  s32Round.io.roundingMode := modeReg
  s32Round.io.detectTininess := tininess_afterRounding
  io.s32ToFP32 := fNFromRecFN(8, 24, s32Round.io.out)

  private val fp32ToS32 = Module(new RecFNToIN(8, 24, 32))
  fp32ToS32.io.in := fp32RecReg
  fp32ToS32.io.roundingMode := modeReg
  fp32ToS32.io.signedOut := true.B
  io.fp32ToS32 := fp32ToS32.io.out

  private val fp16ToFP32 = Module(new RecFNToRecFN(5, 11, 8, 24))
  fp16ToFP32.io.in := fp16RecReg
  fp16ToFP32.io.roundingMode := modeReg
  fp16ToFP32.io.detectTininess := tininess_afterRounding
  private val fp16Converted = fNFromRecFN(8, 24, fp16ToFP32.io.out)
  private val fp16Input = inputReg(15, 0)
  private val fp16IsNaN = fp16Input(14, 10).andR && fp16Input(9, 0).orR
  private val fp16InputQuietPayload =
    (fp16Input(9, 0) << 13) | "h400000".U(23.W)
  io.fp16ToFP32 := Mux(
    fp16IsNaN,
    Cat(fp16Input(15), "hff".U(8.W), fp16InputQuietPayload),
    fp16Converted
  )

  io.bf16ToFP32 := Cat(inputReg(15, 0), 0.U(16.W))

  private val fp32ToFP16 = Module(new RecFNToRecFN(8, 24, 5, 11))
  fp32ToFP16.io.in := fp32RecReg
  fp32ToFP16.io.roundingMode := modeReg
  fp32ToFP16.io.detectTininess := tininess_afterRounding
  private val fp16Result = fNFromRecFN(5, 11, fp32ToFP16.io.out)

  private val fp32ToBF16 = Module(new RecFNToRecFN(8, 24, 8, 8))
  fp32ToBF16.io.in := fp32RecReg
  fp32ToBF16.io.roundingMode := modeReg
  fp32ToBF16.io.detectTininess := tininess_afterRounding
  private val bf16Result = fNFromRecFN(8, 8, fp32ToBF16.io.out)

  private val fp32IsNaN = inputReg(30, 23).andR && inputReg(22, 0).orR
  private val fp32ToFP16QuietPayload = inputReg(22, 13) | "h200".U(10.W)
  private val bf16QuietPayload = inputReg(22, 16) | "h40".U(7.W)
  io.fp32ToFP16 := Mux(
    fp32IsNaN,
    Cat(inputReg(31), "h1f".U(5.W), fp32ToFP16QuietPayload),
    fp16Result
  )
  io.fp32ToBF16 := Mux(
    fp32IsNaN,
    Cat(inputReg(31), "hff".U(8.W), bf16QuietPayload),
    bf16Result
  )
}

@instantiable
class ConvertGroup(params: VecParams) extends Module {
    require(params.subRegLaneWidth == 16, "MXFP8 conversion requires 16 lanes per SubCore")
    require(params.subRegLaneWidth % 2 == 0, "Convert narrowing requires an even lane count")
    @public val io = IO(new Bundle {
      val req = Flipped(Valid(new VecALUReq(params)))
      val resp = Valid(new SubRegfileWriteReq(params))
    })
    private val ratio = params.convertRatio
    private val unitCount = params.subRegLaneWidth / ratio
    private val slotWidth = math.max(1, log2Ceil(ratio))
    private val laneIdxWidth = log2Ceil(params.subRegLaneWidth)
    private def laneIdx(unit: Int, slot: UInt): UInt = {
      val idx = Wire(UInt(laneIdxWidth.W))
      val slotExt = Wire(UInt(laneIdxWidth.W))
      slotExt := slot
      idx := (unit * ratio).U(laneIdxWidth.W) + slotExt
      idx
    }
    val slot = RegInit(0.U(slotWidth.W))
    val regReq = RegInit(0.U.asTypeOf(Valid(new VecALUReq(params))))

    val regResp = RegInit(0.U.asTypeOf(Valid(new SubRegfileWriteReq(params))))
    val lastLaunchSlot = slot === (ratio - 1).U
    val canAccept = !regReq.valid || lastLaunchSlot

  
    when(io.req.valid) {
      assert(canAccept, "Group5 received request while busy")
      regReq.bits := io.req.bits
      regReq.valid := true.B
      slot := 0.U
    }.elsewhen(regReq.valid) {
      when(lastLaunchSlot) {
        regReq.valid := false.B
      }.otherwise {
        slot := slot + 1.U
      }
    }
    val isS32ToFP32 = regReq.bits.cmd.groupOp === ConvertGroupOp.S32ToFP32
    val isFP32ToS32 = regReq.bits.cmd.groupOp === ConvertGroupOp.FP32ToS32
    val isFP16ToFP32 = regReq.bits.cmd.groupOp === ConvertGroupOp.FP16ToFP32
    val isBF16ToFP32 = regReq.bits.cmd.groupOp === ConvertGroupOp.BF16ToFP32
    val isFP32ToFP16 = regReq.bits.cmd.groupOp === ConvertGroupOp.FP32ToFP16
    val isFP32ToBF16 = regReq.bits.cmd.groupOp === ConvertGroupOp.FP32ToBF16
    val isBF16ToMXFP8 = regReq.bits.cmd.groupOp === ConvertGroupOp.BF16ToMXFP8
    val implementedOp = isS32ToFP32 || isFP32ToS32 || isFP16ToFP32 ||
      isBF16ToFP32 || isFP32ToFP16 || isFP32ToBF16 || isBF16ToMXFP8
    when(regReq.valid) {
      assert(implementedOp, "Convert operation is not implemented")
      assert(regReq.bits.cmd.rm <= 4.U, "Convert rounding mode is reserved")
    }

    val launchValid = regReq.valid && implementedOp
    val launchSlot = slot
    val launchLast = launchValid && lastLaunchSlot

    val returnValid = RegNext(launchValid, false.B)
    val returnSlot = RegEnable(launchSlot, launchValid)
    val returnLast = RegEnable(launchLast, launchValid)
    val returnOp = RegEnable(regReq.bits.cmd.groupOp, launchValid)
    val returnAddr = RegEnable(regReq.bits.cmd.dstAddr, launchValid)

    val launchVrs1 = Wire(Vec(unitCount, UInt(32.W)))
    for (unit <- 0 until unitCount) {
      launchVrs1(unit) := Mux1H(
        (0 until ratio).map { s =>
          (launchSlot === s.U) -> regReq.bits.vrs1Data(unit * ratio + s)
        }
      )
    }
    val convertLanes = Seq.fill(unitCount)(Module(new PipelinedConvertLane))
    for (unit <- 0 until unitCount) {
      convertLanes(unit).io.enable := launchValid && !isBF16ToMXFP8
      convertLanes(unit).io.in := launchVrs1(unit)
      convertLanes(unit).io.mode := regReq.bits.cmd.rm
    }

    val bf16ToMXFP8 = Module(new CvtBF16_MXFP8)
    bf16ToMXFP8.io.in := regReq.bits.vrs1Data.asUInt
    bf16ToMXFP8.io.mode := regReq.bits.cmd.rm
    bf16ToMXFP8.io.func := 0.U
    val mxfp8Result = Reg(UInt((32 * 8 + 8).W))
    when(launchLast && isBF16ToMXFP8) {
      mxfp8Result := bf16ToMXFP8.io.out
    }

    val returnIsNarrow =
      returnOp === ConvertGroupOp.FP32ToFP16 ||
      returnOp === ConvertGroupOp.FP32ToBF16
    val returnIsBF16ToMXFP8 = returnOp === ConvertGroupOp.BF16ToMXFP8

    when(returnValid) {
      when(returnIsBF16ToMXFP8) {
        when(returnLast) {
          for (word <- 0 until 8) {
            regResp.bits.data(word) := mxfp8Result(32 * word + 31, 32 * word)
          }
          regResp.bits.data(8) := mxfp8Result(263, 256)
        }
      }.elsewhen(returnIsNarrow) {
        for (pair <- 0 until params.subRegLaneWidth / 2) {
          val lowLane = 2 * pair
          val highLane = lowLane + 1
          val lowUnit = lowLane / ratio
          val highUnit = highLane / ratio
          val lowHit = returnSlot === (lowLane % ratio).U
          val highHit = returnSlot === (highLane % ratio).U
          val oldWord = regResp.bits.data(lowLane)
          val lowResult = Mux(
            returnOp === ConvertGroupOp.FP32ToFP16,
            convertLanes(lowUnit).io.fp32ToFP16,
            convertLanes(lowUnit).io.fp32ToBF16
          )
          val highResult = Mux(
            returnOp === ConvertGroupOp.FP32ToFP16,
            convertLanes(highUnit).io.fp32ToFP16,
            convertLanes(highUnit).io.fp32ToBF16
          )
          when(lowHit || highHit) {
            val low = Mux(lowHit, lowResult, oldWord(15, 0))
            val high = Mux(highHit, highResult, oldWord(31, 16))
            regResp.bits.data(lowLane) := Cat(high, low)
          }
        }
      }.otherwise {
        for (unit <- 0 until unitCount) {
          val returnLane = laneIdx(unit, returnSlot)
          val laneResult = WireDefault(0.U(32.W))
          switch(returnOp) {
            is(ConvertGroupOp.S32ToFP32) {
              laneResult := convertLanes(unit).io.s32ToFP32
            }
            is(ConvertGroupOp.FP32ToS32) {
              laneResult := convertLanes(unit).io.fp32ToS32
            }
            is(ConvertGroupOp.FP16ToFP32) {
              laneResult := convertLanes(unit).io.fp16ToFP32
            }
            is(ConvertGroupOp.BF16ToFP32) {
              laneResult := convertLanes(unit).io.bf16ToFP32
            }
          }
          regResp.bits.data(returnLane) := laneResult
        }
      }
    }

    regResp.valid := false.B
    when(returnValid && returnLast) {
      regResp.valid := true.B
      regResp.bits.addr := returnAddr
    }

    io.resp := regResp
  }
@instantiable
class VecALU(params: VecParams) extends Module {
    @public val io = IO(new Bundle {
      val req = Flipped(Valid(new VecALUReq(params)))
      val writeData = Output(
        Vec(
            params.aluGroupCount,
            Valid(new SubRegfileWriteReq(params))
          ))
      val scalarResult = Output(Valid(UInt(params.subRegLaneWidth.W)))
    })
    // 初始化
    for (i <- 0 until params.aluGroupCount) {
      io.writeData(i).valid := false.B
      io.writeData(i).bits := 0.U.asTypeOf(new SubRegfileWriteReq(params))
    }
    io.scalarResult.valid := false.B
    io.scalarResult.bits := 0.U

    val groupValid = VecInit.tabulate(params.aluGroupCount) { group =>
      io.req.valid && io.req.bits.cmd.group === group.U
    }    

    //再发射间隔：ratio拍

    //group0 : 2 + ratio - 1 = 2 拍 MuxMinMaxCompare —— 选择器 最大最小 对比  
    private val muxminmaxcompareDef = Definition(new MuxMinMaxCompareGroup(params))
    val muxminmaxcompare = Instance(muxminmaxcompareDef).io
    muxminmaxcompare.req.bits := io.req.bits
    muxminmaxcompare.req.valid := groupValid(FlexVecALUGroup.MuxMinMaxCompareId)
    io.writeData(FlexVecALUGroup.MuxMinMaxCompareId) := muxminmaxcompare.resp
    io.scalarResult := muxminmaxcompare.scalarResult

    //group1:4+ ratio - 1 = 5拍 FPAddSub —— 浮点加减  
    private val fpaddsubDef = Definition(new FPAddSubGroup(params))
    val fpaddsub = Instance(fpaddsubDef).io
    fpaddsub.req.bits := io.req.bits
    fpaddsub.req.valid := groupValid(FlexVecALUGroup.FPAddSubId)
    io.writeData(FlexVecALUGroup.FPAddSubId) := fpaddsub.resp

    //group2：4+ ratio - 1 = 5拍 Multiply —— fp32 int 乘法  
    private val multiplyDef = Definition(new MultiplyGroup(params))
    val multiply = Instance(multiplyDef).io
    multiply.req.bits := io.req.bits
    multiply.req.valid := groupValid(FlexVecALUGroup.MultiplyId)
    io.writeData(FlexVecALUGroup.MultiplyId) := multiply.resp

    //group3：3拍 Integer —— 移位 + 整数加减 + bitwise   
    private val integerDef = Definition(new IntegerGroup(params))
    val integer = Instance(integerDef).io
    integer.req.bits := io.req.bits
    integer.req.valid := groupValid(FlexVecALUGroup.IntegerId)
    io.writeData(FlexVecALUGroup.IntegerId) := integer.resp

    //group4：18拍 sfu  需要确认 输出是否需要额外打一拍
    private val sfuDef = Definition(new SFUGroup(params))
    val sfu = Instance(sfuDef).io
    sfu.req.bits := io.req.bits
    sfu.req.valid := groupValid(FlexVecALUGroup.SFUId)
    io.writeData(FlexVecALUGroup.SFUId) := sfu.resp

    // group5: ratio + 2 拍 Convert
    private val convertDef = Definition(new ConvertGroup(params))
    val convert = Instance(convertDef).io
    convert.req.bits := io.req.bits
    convert.req.valid := groupValid(FlexVecALUGroup.ConvertId)
    io.writeData(FlexVecALUGroup.ConvertId) := convert.resp
}
