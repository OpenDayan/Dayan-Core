package rvtng.flexvec
import hardfloat._
import rvtng.sfu.SpecialFunctionUnit
 import rvtng.neovec.cvt._
import _root_.circt.stage.ChiselStage
import chisel3._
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
class MuxMinMaxCompareGroup(params: VecParams) extends Module {
  val io = IO(new Bundle {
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
  val slot = RegInit(0.U(slotWidth.W))
  //输入寄存
  val regReq = RegInit(0.U.asTypeOf(Valid(new VecALUReq(params))))
  //输出
  val regResp = RegInit(0.U.asTypeOf(Valid(new SubRegfileWriteReq(params))))
  // val regScalarResult = RegInit(0.U.asTypeOf(Valid(UInt(params.subRegLaneWidth.W))))
  val regScalarResultBits = RegInit(VecInit(Seq.fill(params.subRegLaneWidth)(false.B)))
  val regScalarResultValid = RegInit(false.B)
  val lastLaunchSlot = slot === (ratio - 1).U
  val launchActive = RegInit(false.B)

  // regReq.valid := io.req.valid
  //第一拍进行数据寄存 上游保证 regReq.valid 期间绝对没有请求
  when(io.req.valid){
    assert(!regReq.valid, "Group0 received request while busy")
    regReq.bits := io.req.bits
    regReq.valid:= true.B
    launchActive := true.B
    slot := 0.U
  }
  //regReq.valid：Group仍然忙，保存的请求仍属于当前指令
  //第二拍 进行循环发射
  when(launchActive) {
      when(lastLaunchSlot) {
        // 最后一个slot已经送入计算单元
        launchActive := false.B
      }.otherwise {
        slot := slot + 1.U
      }
    }
  // 计算单元输入
  val launchValid = regReq.valid && launchActive
  val launchSlot = slot
  val launchLast = launchValid && lastLaunchSlot

  //unit 返回端 不是最终返回端
  val returnValid = launchValid
  val returnSlot = launchSlot
  val returnLast = launchLast

  // val selectMask = Wire(Vec(params.subRegLaneWidth, Bool()))
  // val result = Wire(Vec(params.subRegLaneWidth, UInt(32.W)))
  

  // val less = (regReq.bits.cmd.groupOp == MuxMinMaxCompareOp.IntMaxMin &&  !regReq.bits.cmd.imm(0))
  //             || (((regReq.bits.cmd.groupOp == MuxMinMaxCompareOp.IntCmp) || (regReq.bits.cmd.groupOp == MuxMinMaxCompareOp.FloatCmp)) && regReq.bits.cmd.imm(2))
  // val greater = (regReq.bits.cmd.groupOp == MuxMinMaxCompareOp.IntMaxMin &&  regReq.bits.cmd.imm(0))
  //             || (((regReq.bits.cmd.groupOp == MuxMinMaxCompareOp.IntCmp) || (regReq.bits.cmd.groupOp == MuxMinMaxCompareOp.FloatCmp)) && regReq.bits.cmd.imm(0))
  // val equal = ((regReq.bits.cmd.groupOp == MuxMinMaxCompareOp.IntCmp) || (regReq.bits.cmd.groupOp == MuxMinMaxCompareOp.FloatCmp)) && regReq.bits.cmd.imm(1)         
  val isCmp =
    (regReq.bits.cmd.groupOp === MuxMinMaxCompareOp.IntCmp) ||
    (regReq.bits.cmd.groupOp === MuxMinMaxCompareOp.FloatCmp)

  val isMaxMin =
    (regReq.bits.cmd.groupOp === MuxMinMaxCompareOp.IntMaxMin)||
    (regReq.bits.cmd.groupOp === MuxMinMaxCompareOp.FloatMaxMin)
  val isFloat =
    (regReq.bits.cmd.groupOp === MuxMinMaxCompareOp.FloatCmp) ||
    (regReq.bits.cmd.groupOp === MuxMinMaxCompareOp.FloatMaxMin)
  val isMux =
    regReq.bits.cmd.groupOp === MuxMinMaxCompareOp.Mux2
  //假定 imm(0)=0 表示 Min，imm(0)=1 表示 Max
  val less =
    (isMaxMin && !regReq.bits.cmd.imm(0)) ||
    (isCmp && regReq.bits.cmd.imm(2))
  val equal =
    isCmp && regReq.bits.cmd.imm(1)
  val greater =
    (isMaxMin && regReq.bits.cmd.imm(0)) ||
    (isCmp && regReq.bits.cmd.imm(0))
  // val resultValid = regReq.valid && (isMux || isMaxMin)
  // val scalarResultValid = regReq.valid && isCmp

  // val regResultValid =  RegNext(resultValid, false.B)
  // val regResultAddr =  RegEnable(regReq.bits.cmd.dstAddr,resultValid)
  // val regResultData =  RegEnable(result,resultValid)

  // val regScalarResultValid = RegNext(scalarResultValid, false.B)
  // val regScalarResultData = RegEnable( selectMask.asUInt,scalarResultValid)
  // val regScalarBits = RegInit(VecInit(Seq.fill(params.subRegLaneWidth)(false.B)))
  // val regScalarResultBits = RegInit(VecInit(Seq.fill(params.subRegLaneWidth)(false.B)))
  val launchVrs1 = Wire(Vec(unitCount, UInt(32.W)))
  val launchVrs2 = Wire(Vec(unitCount, UInt(32.W)))
  val launchMask = Wire(Vec(unitCount, Bool()))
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
    launchMask(unit) := Mux1H(
      (0 until ratio).map { s =>
        (launchSlot === s.U) -> regReq.bits.scalarMask(unit * ratio + s)
      }
    )
  }

  for (unit <- 0 until unitCount){
    val launchLane = laneIdx(unit, launchSlot)
    val returnLane = laneIdx(unit, returnSlot)
    val a = launchVrs1(unit)
    val b = launchVrs2(unit)

    val intLess = a.asSInt < b.asSInt
    val intEqual = a === b
    val intGreater = a.asSInt > b.asSInt

    val fpCompare = Module(new CompareRecFN(8, 24))
    fpCompare.io.a := recFNFromFN(8, 24, a)
    fpCompare.io.b := recFNFromFN(8, 24, b)
    fpCompare.io.signaling := false.B

    val rawLess = Mux(isFloat, fpCompare.io.lt, intLess)
    val rawEqual = Mux(isFloat, fpCompare.io.eq, intEqual)
    val rawGreater = Mux(isFloat, fpCompare.io.gt, intGreater)

    // selectMask(lane) :=
    //   (less && rawLess) ||
    //   (equal && rawEqual) ||
    //   (greater && rawGreater)
    val laneSelect =
      (less && rawLess) ||
      (equal && rawEqual) ||
      (greater && rawGreater)
      //HardFloat 遇到 NaN 时，lt/eq/gt 都是0 Max/Min 当前会选择 vrs2。是否符合指令要求
    // result(lane) := Mux(
    //   isMaxMin,
    //   Mux(
    //     selectMask(lane),
    //     regReq.bits.vrs1Data(lane),
    //     regReq.bits.vrs2Data(lane)
    //   ),
    //   Mux(
    //     regReq.bits.scalarMask(lane),
    //     regReq.bits.vrs2Data(lane),
    //     regReq.bits.vrs1Data(lane)
    //   )
    // )
    
    val laneResult = Mux(
      isMaxMin,
      Mux(laneSelect,a,b),
      Mux(launchMask(unit),b,a)
    )
    when(returnValid) {
      regResp.bits.data(returnLane) := laneResult
      regScalarResultBits(returnLane) := laneSelect
    }
    
  }
  // regScalarResult.bits := regScalarBits.asUInt
  // io.resp.bits.data :=  regResultData
  // io.resp.bits.addr := regResultAddr
  // io.resp.valid := regResultValid 
  // io.scalarResult.valid := regScalarResultValid
  // io.scalarResult.bits := regScalarResultData
  regResp.valid := false.B
  regScalarResultValid := false.B
  val returnComplete = returnValid && returnLast
  when(returnComplete) {
    when(isCmp) {
      regScalarResultValid := true.B
    }.elsewhen(isMux || isMaxMin) {
      regResp.valid := true.B
      regResp.bits.addr := regReq.bits.cmd.dstAddr
    }
  }
  // 输出后释放 Group
  val outputDone = regResp.valid || regScalarResultValid

  when(outputDone) {
    regReq.valid := false.B
  }
  io.resp := regResp
  io.scalarResult.valid := regScalarResultValid
  io.scalarResult.bits := regScalarResultBits.asUInt

}

class FPAddSubGroup(params: VecParams) extends Module {
    val io = IO(new Bundle {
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
    val launchActive = RegInit(false.B)

    val regReq = RegInit(0.U.asTypeOf(Valid(new VecALUReq(params))))
    val regResp = RegInit(0.U.asTypeOf(Valid(new SubRegfileWriteReq(params))))

    // regReq.valid := io.req.valid
    val lastLaunchSlot = slot === (ratio - 1).U
    when(io.req.valid) {
      assert(!regReq.valid, "FPAddSubGroup received request while busy")

      regReq.bits := io.req.bits
      regReq.valid := true.B
      launchActive := true.B
      slot := 0.U
    }
    when(launchActive) {
      when(lastLaunchSlot) {
        launchActive := false.B
      }.otherwise {
        slot := slot + 1.U
      }
    }
    // when(io.req.valid){
    //   regReq.bits := io.req.bits
    // }
    val isAdd = regReq.bits.cmd.groupOp === FPAddSubGroupOp.Add
    val isSub = regReq.bits.cmd.groupOp === FPAddSubGroupOp.Sub
    val opValid = isAdd || isSub

    val launchValid = regReq.valid && launchActive && opValid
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

    // val roundedResult = Wire(Vec(params.subRegLaneWidth, UInt(32.W)))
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
  // val s2Valid = RegNext(s1Valid, false.B)
  // val s2DstAddr = RegEnable(s1DstAddr, s1Valid)
  regResp.valid := false.B
  when(returnValid && returnLast) {
    regResp.valid := true.B
    regResp.bits.addr := returnAddr
  }

  // val s3Valid = RegNext(s2Valid, false.B)
  // val s3DstAddr = RegEnable(s2DstAddr, s2Valid)
  // val s3Result = RegEnable(roundedResult, s2Valid)

  // io.resp.valid := s3Valid
  // io.resp.bits.addr := s3DstAddr
  // io.resp.bits.data := s3Result
  when(regResp.valid) {
    regReq.valid := false.B
  }
  io.resp := regResp
}
class MultiplyGroup(params: VecParams) extends Module {
    val io = IO(new Bundle {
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
    val launchActive = RegInit(false.B)
    val lastLaunchSlot = slot === (ratio - 1).U

    // val regReq = RegInit(0.U.asTypeOf(Valid(new VecALUReq(params))))
    // regReq.valid := io.req.valid
    // when(io.req.valid){
    //   regReq.bits := io.req.bits
    // }

    val isFP32Mul = regReq.bits.cmd.groupOp === MultiplyGroupOp.FP32Mul
    val isUIntMul24 = regReq.bits.cmd.groupOp === MultiplyGroupOp.UIntMul24
    val opValid = isFP32Mul || isUIntMul24

    val launchValid = regReq.valid && launchActive && opValid
    val launchSlot = slot
    val launchLast = launchValid && lastLaunchSlot

    val intLaunchValid = launchValid && isUIntMul24
    val fpLaunchValid  = launchValid && isFP32Mul

    when(io.req.valid) {
      assert(!regReq.valid, "MultiplyGroup received request while busy")
      regReq.bits := io.req.bits
      regReq.valid := true.B
      launchActive := true.B
      slot := 0.U
    }
    when(launchActive) {
      when(lastLaunchSlot) {
        launchActive := false.B
      }.otherwise {
        slot := slot + 1.U
      }
    }
    
    //mul24
    val intValidS1 = RegNext(intLaunchValid, false.B)
    val intSlotS1 = RegEnable(launchSlot, intLaunchValid)
    val intLastS1 = RegEnable(launchLast, intLaunchValid)
    val intAddrS1 = RegEnable(regReq.bits.cmd.dstAddr, intLaunchValid)

    val intValidS2 = RegNext(intValidS1, false.B)
    val intSlotS2 = RegEnable(intSlotS1, intValidS1)
    val intLastS2 = RegEnable(intLastS1, intValidS1)
    val intAddrS2 = RegEnable(intAddrS1, intValidS1)

    val intReturnValid = intValidS2
    val intReturnSlot = intSlotS2
    val intReturnLast = intLastS2
    val intReturnAddr = intAddrS2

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
      val a24 = launchVrs1(unit)(23, 0)
      val b24 = launchVrs2(unit)(23, 0)
      val product = a24 * b24 // 48位
      
      val intResultS1 = RegEnable(product(31, 0),intLaunchValid)

      val intResultS2 = RegEnable(intResultS1,intValidS1)

      val returnLane = laneIdx(unit, intReturnSlot)

      when(intReturnValid) {
        regResp.bits.data(returnLane) := intResultS2
      }
    }
    // val intValidS1 = RegNext(regReq.valid && isUIntMul24, false.B)
    // val intResultS1 = RegEnable(intResult, regReq.valid && isUIntMul24)
    // val intAddrS1 = RegEnable(regReq.bits.cmd.dstAddr, regReq.valid && isUIntMul24)

    // val intValidS2 = RegNext(intValidS1, false.B)
    // val intResultS2 = RegEnable(intResultS1, intValidS1)
    // val intAddrS2 = RegEnable(intAddrS1, intValidS1)

    // val intValidS3 = RegNext(intValidS2, false.B)
    // val intAddrS3 = RegEnable(intAddrS2, intValidS2)
    // val intResultS3 = RegEnable(intResultS2, intValidS2)
    
    //mul
    // val fpReqValid = regReq.valid && isFP32Mul
    val fpValidS1 = RegNext(fpLaunchValid, false.B)
    val fpSlotS1 = RegEnable(launchSlot, fpLaunchValid)
    val fpLastS1 = RegEnable(launchLast, fpLaunchValid)
    val fpRmS1 = RegEnable(regReq.bits.cmd.rm, fpLaunchValid)
    val fpAddrS1 = RegEnable(regReq.bits.cmd.dstAddr, fpLaunchValid)

    val fpValidS2 = RegNext(fpValidS1, false.B)
    val fpSlotS2 = RegEnable(fpSlotS1, fpValidS1)
    val fpLastS2 = RegEnable(fpLastS1, fpValidS1)
    val fpRmS2 = RegEnable(fpRmS1, fpValidS1)
    val fpAddrS2 = RegEnable(fpAddrS1, fpValidS1)

    val fpReturnValid = fpValidS2
    val fpReturnSlot = fpSlotS2
    val fpReturnLast = fpLastS2
    val fpReturnAddr = fpAddrS2

    // val fpValidS1 = RegNext(fpReqValid, false.B)
    // val fpRmS1 = RegEnable(regReq.bits.cmd.rm, fpReqValid)
    // val fpAddrS1 = RegEnable(regReq.bits.cmd.dstAddr, fpReqValid)

    // val fpValidS2 = RegNext(fpValidS1, false.B)
    // val fpRmS2 = RegEnable(fpRmS1, fpValidS1)
    // val fpAddrS2 = RegEnable(fpAddrS1, fpValidS1)

    // val fpResult = Wire(Vec(params.subRegLaneWidth, UInt(32.W)))

    for (unit <- 0 until unitCount) {
      val launchLane = laneIdx(unit, launchSlot)
      val returnLane = laneIdx(unit, fpReturnSlot)
      val s1A = RegEnable(
        rawFloatFromFN(8, 24, launchVrs1(unit)),
        fpLaunchValid
      )
      val s1B = RegEnable(
        rawFloatFromFN(8, 24, launchVrs2(unit)),
        fpLaunchValid
      )

      // S1 周期中的组合乘法
      val multiplier = Module(new MulRawFN(8, 24))
      multiplier.io.a := s1A
      multiplier.io.b := s1B

      // S1 结束时捕获，进入 S2
      val s2RawOut = RegEnable(multiplier.io.rawOut, fpValidS1)
      val s2Invalid = RegEnable(multiplier.io.invalidExc, fpValidS1)
      
      // S2 周期中的组合舍入
      val rounder = Module(new RoundRawFNToRecFN(8, 24, 0))
      rounder.io.in := s2RawOut
      rounder.io.invalidExc := s2Invalid
      rounder.io.infiniteExc := false.B
      rounder.io.roundingMode := fpRmS2
      rounder.io.detectTininess := false.B

      val unitResult = fNFromRecFN(8, 24, rounder.io.out)
      when(fpReturnValid) {
        regResp.bits.data(returnLane) := unitResult
      }
    }
    assert(
      !(fpReturnValid && fpReturnLast && intReturnValid && intReturnLast),
      "FP32Mul and UIntMul24 responses conflict"
    )
    
    regResp.valid := false.B

    when(intReturnValid && intReturnLast) {
      regResp.valid := true.B
      regResp.bits.addr := intReturnAddr
    }
    when(fpReturnValid && fpReturnLast) {
      regResp.valid := true.B
      regResp.bits.addr := fpReturnAddr
    }

    when(regResp.valid) {
      regReq.valid := false.B
    }

    io.resp := regResp
}

class IntegerGroup(params: VecParams) extends Module {
  val io = IO(new Bundle {
    val req = Flipped(Valid(new VecALUReq(params)))
    val resp = Valid(new SubRegfileWriteReq(params))
  })
    
  // val regReq = RegInit(0.U.asTypeOf(Valid(new VecALUReq(params))))
  // regReq.valid := io.req.valid
  // when(io.req.valid){
  //   regReq.bits := io.req.bits
  // }
  // val result = Wire(Vec(params.subRegLaneWidth, UInt(32.W)))
  // result := 0.U.asTypeOf(result)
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
  val launchActive = RegInit(false.B)

  // regReq.valid := io.req.valid
  //第一拍进行数据寄存 上游保证 regReq.valid 期间绝对没有请求
  when(io.req.valid){
    assert(!regReq.valid, "Group0 received request while busy")
    regReq.bits := io.req.bits
    regReq.valid:= true.B
    launchActive := true.B
    slot := 0.U
  }
  //regReq.valid：Group仍然忙，保存的请求仍属于当前指令
  //第二拍 进行循环发射
  when(launchActive) {
      when(lastLaunchSlot) {
        // 最后一个slot已经送入计算单元
        launchActive := false.B
      }.otherwise {
        slot := slot + 1.U
      }
    }
  // 计算单元输入
  val launchValid = regReq.valid && launchActive
  val launchSlot = slot
  val launchLast = launchValid && lastLaunchSlot

  //unit 返回端 不是最终返回端
  val returnValid = launchValid
  val returnSlot = launchSlot
  val returnLast = launchLast


  val opValid =
    regReq.bits.cmd.groupOp >= IntegerGroupOp.VvRol &&
    regReq.bits.cmd.groupOp <= IntegerGroupOp.VSrl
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
  // val resultValid = regReq.valid && opValid

  // val regResultValid = RegNext(resultValid, false.B)
  // val regResultAddr = RegEnable(regReq.bits.cmd.dstAddr,resultValid)
  // val regResultData = RegEnable(result,resultValid)

  // io.resp.valid := regResultValid
  // io.resp.bits.addr := regResultAddr
  // io.resp.bits.data := regResultData
  regResp.valid := false.B

  when(returnValid && returnLast) {
    regResp.valid := true.B
    regResp.bits.addr := regReq.bits.cmd.dstAddr
  }
  when(regResp.valid) {
    regReq.valid := false.B
  }

  io.resp := regResp
}
class SFUGroup(params: VecParams) extends Module {
    val io = IO(new Bundle {
      val req = Flipped(Valid(new VecALUReq(params)))
      val resp = Valid(new SubRegfileWriteReq(params))
    })
    
    val addrWidth = params.log2MaxThreadCount + params.log2VecRegCount
    // val result = Wire(Vec(params.subRegLaneWidth, UInt(32.W)))
    // val regReq = RegInit(
    //   0.U.asTypeOf(Valid(new VecALUReq(params)))
    // )
    // regReq.valid := io.req.valid
    // when(io.req.valid) {
    //   regReq.bits := io.req.bits
    // }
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

    val slot = RegInit(0.U(slotWidth.W))
    val launchActive = RegInit(false.B)

    val regReq = RegInit( 0.U.asTypeOf(Valid(new VecALUReq(params))))

    val regResp = RegInit(0.U.asTypeOf(Valid(new SubRegfileWriteReq(params))))

    val lastLaunchSlot = slot === (ratio - 1).U

    when(io.req.valid) {
      assert(!regReq.valid, "SFUGroup received request while busy")

      regReq.bits := io.req.bits
      regReq.valid := true.B
      launchActive := true.B
      slot := 0.U
    }
    when(launchActive) {
      when(lastLaunchSlot) {
        launchActive := false.B
      }.otherwise {
        slot := slot + 1.U
      }
  }

    val opValid = regReq.bits.cmd.groupOp <= SFUGroupOp.Rcp
    when(regReq.valid) {
      assert(opValid, "Unsupported SFU operation")
    }
    val launchValid = regReq.valid && launchActive && opValid
    val launchSlot = slot
    val launchLast = launchValid && lastLaunchSlot
    // val calcValid = regReq.valid && opValid
    val cores = Seq.fill(unitCount) {
      Module(new SpecialFunctionUnit())
    }
    val sfuLatency = cores.head.PIPELINE_DEPTH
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
      // result(lane) := cores(lane).io.output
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

    // io.resp.valid := validPipe(sfuLatency - 1)
    // io.resp.bits.addr := addrPipe(sfuLatency - 1)
    // io.resp.bits.data := result

    // when(io.resp.valid) {
    //   for (lane <- 0 until params.subRegLaneWidth) {
    //     assert(cores(lane).io.valid_out, "SFU result valid latency mismatch")
    //   }
    // }
    // val coreResultValid = validPipe(sfuLatency - 1)
    // val coreResultAddr = addrPipe(sfuLatency - 1)
    val returnValid = validPipe(sfuLatency - 1)
    val returnAddr = addrPipe(sfuLatency - 1)
    val returnSlot = slotPipe(sfuLatency - 1)
    val returnLast = lastPipe(sfuLatency - 1)
  //   when(coreResultValid) {
  //   for (lane <- 0 until params.subRegLaneWidth) {
  //     assert(
  //       cores(lane).io.valid_out,
  //       "SFU result valid latency mismatch"
  //     )
  //   }
  // }
  // // 最终输出寄存器
  // val regResultValid = RegNext(coreResultValid, false.B)
  // val regResultAddr = RegEnable(coreResultAddr,coreResultValid)
  // val regResultData = RegEnable(result,coreResultValid)
  // io.resp.valid := regResultValid
  // io.resp.bits.addr := regResultAddr
  // io.resp.bits.data := regResultData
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
    when(regResp.valid) {
      regReq.valid := false.B
    }
    io.resp := regResp


}
class ConvertGroup(params: VecParams) extends Module {
    val io = IO(new Bundle {
      val req = Flipped(Valid(new VecALUReq(params)))
      val resp = Valid(new SubRegfileWriteReq(params))
    })
    //目前实现：
    //   S32  -> FP32
    //   FP32 -> S32
    //   BF16 -> FP32
    //   FP32 -> BF16
    //待实现：
    //   FP16 -> FP32
    //   FP32 -> FP16
    //   BF16 -> MXFP8
    //   BF16 -> NVFP4
    // val regReq = RegInit(0.U.asTypeOf(Valid(new VecALUReq(params))))
    // regReq.valid := io.req.valid
    // when(io.req.valid){
    //   regReq.bits := io.req.bits
    // }
    // val result = Wire(Vec(params.subRegLaneWidth, UInt(32.W)))
    // result := 0.U.asTypeOf(result)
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
    val launchActive = RegInit(false.B)

    val regReq = RegInit(0.U.asTypeOf(Valid(new VecALUReq(params))))

    val regResp = RegInit(0.U.asTypeOf(Valid(new SubRegfileWriteReq(params))))

    val lastLaunchSlot = slot === (ratio - 1).U
    when(io.req.valid) {
      assert(!regReq.valid, "ConvertGroup received request while busy")

      regReq.bits := io.req.bits
      regReq.valid := true.B
      launchActive := true.B
      slot := 0.U
    }
    when(launchActive) {
      when(lastLaunchSlot) {
        launchActive := false.B
      }.otherwise {
        slot := slot + 1.U
      }
    }
    val isS32ToFP32 = regReq.bits.cmd.groupOp === ConvertGroupOp.S32ToFP32
    val isFP32ToS32 = regReq.bits.cmd.groupOp === ConvertGroupOp.FP32ToS32
    val isBF16ToFP32 = regReq.bits.cmd.groupOp === ConvertGroupOp.BF16ToFP32
    val isFP32ToBF16 = regReq.bits.cmd.groupOp === ConvertGroupOp.FP32ToBF16
    val implementedOp = isS32ToFP32 || isFP32ToS32 || isBF16ToFP32 || isFP32ToBF16
    when(regReq.valid) {
      assert(implementedOp, "Convert operation is not implemented")
    }
    // val calcValid = regReq.valid && implementedOp

    val launchValid = regReq.valid && launchActive && implementedOp
    val launchSlot = slot
    val launchLast = launchValid && lastLaunchSlot

    val returnValid = launchValid
    val returnSlot = launchSlot
    val returnLast = launchLast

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
      val returnLane = laneIdx(unit, returnSlot)
      val input32 = launchVrs1(unit)
      val input16 = input32(15, 0)
      val s32ToFP32 = Module(new CvtS32_FP32)
      s32ToFP32.io.in := input32
      s32ToFP32.io.mode := regReq.bits.cmd.rm
      s32ToFP32.io.func := 0.U

      val fp32ToS32 = Module(new CvtFP32_S32)
      fp32ToS32.io.in := input32
      fp32ToS32.io.mode := regReq.bits.cmd.rm
      fp32ToS32.io.func := 0.U

      val bf16ToFP32 = Module(new CvtBF16_FP32)
      bf16ToFP32.io.in := input16
      bf16ToFP32.io.mode := regReq.bits.cmd.rm
      bf16ToFP32.io.func := 0.U

      val fp32ToBF16 = Module(new CvtFP32_BF16)
      fp32ToBF16.io.in := input32
      fp32ToBF16.io.mode := regReq.bits.cmd.rm
      fp32ToBF16.io.func := 0.U
      val laneResult = WireDefault(0.U(32.W))
      switch(regReq.bits.cmd.groupOp) {
        is(ConvertGroupOp.S32ToFP32) {
          laneResult := s32ToFP32.io.out
        }
        is(ConvertGroupOp.FP32ToS32) {
          laneResult := fp32ToS32.io.out
        }
        is(ConvertGroupOp.BF16ToFP32) {
          laneResult := bf16ToFP32.io.out
        }
        is(ConvertGroupOp.FP32ToBF16) {
          laneResult := Cat(0.U(16.W), fp32ToBF16.io.out)
        }
      }
      when(returnValid) {
        regResp.bits.data(returnLane) := laneResult
      }
    }
    // val resultValid = RegNext(calcValid, false.B)
    // val resultAddr = RegEnable(regReq.bits.cmd.dstAddr, calcValid)
    // val resultReg = RegEnable(result, calcValid)

    // io.resp.valid := resultValid
    // io.resp.bits.addr := resultAddr
    // io.resp.bits.data := resultReg
    // when(regReq.valid) {
    //   assert(
    //     implementedOp,
    //     "Convert operation is not implemented"
    //   )
    // }
    regResp.valid := false.B

    when(returnValid && returnLast) {
      regResp.valid := true.B
      regResp.bits.addr := regReq.bits.cmd.dstAddr
    }
    when(regResp.valid) {
      regReq.valid := false.B
    }

    io.resp := regResp
  }
class VecALU(params: VecParams) extends Module {
    val io = IO(new Bundle {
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

    //group0 : 2 + ratio - 1 = 2 拍 MuxMinMaxCompare —— 选择器 最大最小 对比  
    val muxminmaxcompare = Module(new MuxMinMaxCompareGroup(params)).io
    muxminmaxcompare.req.bits := io.req.bits
    muxminmaxcompare.req.valid := groupValid(FlexVecALUGroup.MuxMinMaxCompareId)
    io.writeData(FlexVecALUGroup.MuxMinMaxCompareId) := muxminmaxcompare.resp
    io.scalarResult := muxminmaxcompare.scalarResult

    //group1:4+ ratio - 1 = 5拍 FPAddSub —— 浮点加减 
    val fpaddsub = Module(new FPAddSubGroup(params)).io
    fpaddsub.req.bits := io.req.bits
    fpaddsub.req.valid := groupValid(FlexVecALUGroup.FPAddSubId)
    io.writeData(FlexVecALUGroup.FPAddSubId) := fpaddsub.resp

    //group2：4拍 Multiply —— fp32 int 乘法  
    val multiply = Module(new MultiplyGroup(params)).io
    multiply.req.bits := io.req.bits
    multiply.req.valid := groupValid(FlexVecALUGroup.MultiplyId)
    io.writeData(FlexVecALUGroup.MultiplyId) := multiply.resp

    //group3：2拍 Integer —— 移位 + 整数加减 + bitwise   
    val integer = Module(new IntegerGroup(params)).io
    integer.req.bits := io.req.bits
    integer.req.valid := groupValid(FlexVecALUGroup.IntegerId)
    io.writeData(FlexVecALUGroup.IntegerId) := integer.resp

    //group4：11拍 sfu  需要确认 输出是否需要额外打一拍
    val sfu = Module(new SFUGroup(params)).io
    sfu.req.bits := io.req.bits
    sfu.req.valid := groupValid(FlexVecALUGroup.SFUId)
    io.writeData(FlexVecALUGroup.SFUId) := sfu.resp

    // group5: 2拍 Convert
    val convert = Module(new ConvertGroup(params)).io
    convert.req.bits := io.req.bits
    convert.req.valid := groupValid(FlexVecALUGroup.ConvertId)
    io.writeData(FlexVecALUGroup.ConvertId) := convert.resp
}
