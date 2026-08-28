package rvtng.flexvec
import rvtng.fpmath.vec.{CvtBF16_MXFP8, CvtLatency, PipelinedF32AddSubUnit, PipelinedF32MulUnit, PipelinedFloatConvertLane, VecCompare32, VecIntegerLane, VecIntegerLaneOp}
import rvtng.sfu.SpecialFunctionUnit
import rvtng.utils.DayanFastERU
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
    val ERUId              = 6

    val MuxMinMaxCompare = MuxMinMaxCompareId.U(3.W)
    val FPAddSub         = FPAddSubId.U(3.W)
    val Multiply         = MultiplyId.U(3.W)
    val Integer          = IntegerId.U(3.W)
    val SFU              = SFUId.U(3.W)
    val Convert          = ConvertId.U(3.W)
    val ERU              = ERUId.U(3.W)

  }
  object MuxMinMaxCompareOp {
    val Mux2        = 0.U(4.W)
    val IntCmp      = 1.U(4.W)
    val FloatCmp    = 2.U(4.W)
    val IntMaxMin   = 3.U(4.W)
    val FloatMaxMin = 4.U(4.W)
    val UIntMaxMin  = 5.U(4.W)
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
    val VvRol     = VecIntegerLaneOp.VvRol
    val VvSll     = VecIntegerLaneOp.VvSll
    val VvSra     = VecIntegerLaneOp.VvSra
    val VvSrl     = VecIntegerLaneOp.VvSrl
    val VvAdd     = VecIntegerLaneOp.VvAdd
    val VvSub     = VecIntegerLaneOp.VvSub
    val VvBitwise = VecIntegerLaneOp.VvBitwise
    val VSll      = VecIntegerLaneOp.VSll
    val VSra      = VecIntegerLaneOp.VSra
    val VSrl      = VecIntegerLaneOp.VSrl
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
  object ERUGroupOp {
    val Exp2 = 0.U(4.W)
    val Rcp  = 1.U(4.W)
  }
  object ConvertGroupOp {
    val S32ToFP32   = 0.U(4.W)
    val FP32ToS32   = 1.U(4.W)
    val FP16ToFP32  = 2.U(4.W)
    val BF16ToFP32  = 3.U(4.W)
    val FP32ToFP16  = 4.U(4.W)
    val FP32ToBF16  = 5.U(4.W)
    val BF16ToMXFP8 = 6.U(4.W)
    val BF16ToMXFP4 = 7.U(4.W)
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
    (io.req.bits.cmd.groupOp === MuxMinMaxCompareOp.FloatMaxMin) ||
    (io.req.bits.cmd.groupOp === MuxMinMaxCompareOp.UIntMaxMin)
  val reqIsFloat =
    (io.req.bits.cmd.groupOp === MuxMinMaxCompareOp.FloatCmp) ||
    (io.req.bits.cmd.groupOp === MuxMinMaxCompareOp.FloatMaxMin)
  val reqIsMux = io.req.bits.cmd.groupOp === MuxMinMaxCompareOp.Mux2
  // Private FP32 func5 encodes max/min as 00100/00101. The internal integer
  // max/min operation retains its existing 1=max convention.
  val reqMaxMinIsMax = Mux(reqIsFloat,
    !io.req.bits.cmd.imm(0), io.req.bits.cmd.imm(0))
  val reqLess =
    (reqIsMaxMin && !reqMaxMinIsMax) ||
    (reqIsCmp && io.req.bits.cmd.imm(2))
  val reqEqual = reqIsCmp && io.req.bits.cmd.imm(1)
  val reqGreater =
    (reqIsMaxMin && reqMaxMinIsMax) ||
    (reqIsCmp && io.req.bits.cmd.imm(0))
  val reqLaneSelect = Wire(Vec(params.subRegLaneWidth, Bool()))
  val reqLaneResultSelectB = Wire(Vec(params.subRegLaneWidth, Bool()))
  val comparators = Seq.fill(params.subRegLaneWidth)(Module(new VecCompare32))
  for (lane <- 0 until params.subRegLaneWidth) {
    val compare = comparators(lane)
    compare.a := io.req.bits.vrs1Data(lane)
    compare.b := io.req.bits.vrs2Data(lane)
    compare.isFloat := reqIsFloat
    compare.isUnsigned :=
      io.req.bits.cmd.groupOp === MuxMinMaxCompareOp.UIntMaxMin
    reqLaneSelect(lane) :=
      (reqLess && compare.less) ||
      (reqEqual && compare.equal) ||
      (reqGreater && compare.greater)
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

    val unitLatency = PipelinedF32AddSubUnit.latency
    val returnSlot = ShiftRegister(launchSlot, unitLatency)
    val returnAddr = ShiftRegister(regReq.bits.cmd.dstAddr, unitLatency)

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
    val addSubUnits = Seq.fill(unitCount)(Module(new PipelinedF32AddSubUnit))
    val returnValid = addSubUnits.head.outValid
    val returnLast = returnSlot === (ratio - 1).U
    for (unit <- 0 until unitCount) {
      val exec = addSubUnits(unit)
      exec.inValid := launchValid
      exec.inOp := Cat(regReq.bits.cmd.rm, 0.U(1.W), isSub)
      exec.a := launchVrs1(unit)
      exec.b := launchVrs2(unit)

      val returnLane = laneIdx(unit, returnSlot)
      when(returnValid) {
        assert(exec.outValid === returnValid, "PipelinedF32AddSubUnit valid mismatch")
        regResp.bits.data(returnLane) := exec.c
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
    val mulMode = MuxCase(PipelinedF32MulUnit.FP32, Seq(
      isUIntMul24 -> PipelinedF32MulUnit.UInt24,
      isIntMul24 -> PipelinedF32MulUnit.SInt24
    ))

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
    

    val unitLatency = PipelinedF32MulUnit.latency
    val returnSlot = ShiftRegister(launchSlot, unitLatency)
    val returnAddr = ShiftRegister(regReq.bits.cmd.dstAddr, unitLatency)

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
    val mulUnits = Seq.fill(unitCount)(Module(new PipelinedF32MulUnit))
    val returnValid = mulUnits.head.outValid
    val returnLast = returnSlot === (ratio - 1).U
    for (unit <- 0 until unitCount) {
      val core = mulUnits(unit)

      core.inValid := launchValid
      core.mode := mulMode
      core.a := launchVrs1(unit)
      core.b := launchVrs2(unit)
      core.rm := regReq.bits.cmd.rm

      val returnLane = laneIdx(unit, returnSlot)

      when(returnValid) {
        assert(core.outValid === returnValid, "PipelinedF32MulUnit valid mismatch")
        regResp.bits.data(returnLane) := core.result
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
    val returnLane = laneIdx(unit, returnSlot)
    val lane = Module(new VecIntegerLane)
    lane.op := regReq.bits.cmd.groupOp
    lane.imm := regReq.bits.cmd.imm
    lane.a := launchVrs1(unit)
    lane.b := launchVrs2(unit)
    when(returnValid) {
      regResp.bits.data(returnLane) := lane.result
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
      cores(unit).io.opcode := regReq.bits.cmd.groupOp(2, 0)
      cores(unit).io.input := launchVrs1(unit)
      cores(unit).io.valid_in := launchValid
      cores(unit).io.task_id := 0.U
    }
    val returnValid = cores.head.io.valid_out
    val returnAddr = ShiftRegister(regReq.bits.cmd.dstAddr, sfuLatency)
    val returnSlot = ShiftRegister(launchSlot, sfuLatency)
    val returnLast = returnSlot === (ratio - 1).U

    for (unit <- 0 until unitCount) {
      val returnLane = laneIdx(unit, returnSlot)

      when(returnValid) {
        regResp.bits.data(returnLane) := cores(unit).io.output
        assert(
          cores(unit).io.valid_out === returnValid,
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
@instantiable
class ERUGroup(params: VecParams) extends Module {
    @public val io = IO(new Bundle {
      val req = Flipped(Valid(new VecALUReq(params)))
      val resp = Valid(new SubRegfileWriteReq(params))
    })

    private val ratio = params.eruRatio
    private val unitCount = params.subRegLaneWidth / ratio
    require(unitCount <= 8,
      "DayanFastERU exposes eight physical lanes; increase eruRatio for wider SubCores")
    private val slotWidth = math.max(1, log2Ceil(ratio))
    private val laneIdxWidth = log2Ceil(params.subRegLaneWidth)
    private def laneIdx(unit: Int, slot: UInt): UInt = {
      val idx = Wire(UInt(laneIdxWidth.W))
      idx := (unit * ratio).U + slot
      idx
    }

    val regReq = RegInit(0.U.asTypeOf(Valid(new VecALUReq(params))))
    val regResp = RegInit(0.U.asTypeOf(Valid(new SubRegfileWriteReq(params))))
    val slot = RegInit(0.U(slotWidth.W))
    val lastLaunchSlot = slot === (ratio - 1).U
    val canAccept = !regReq.valid || lastLaunchSlot

    when(io.req.valid) {
      assert(canAccept, "ERU group received request while busy")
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

    val opValid = regReq.bits.cmd.groupOp <= ERUGroupOp.Rcp
    when(regReq.valid) {
      assert(opValid, "Unsupported ERU operation")
    }
    val launchValid = regReq.valid && opValid
    val launchVrs1 = Wire(Vec(8, UInt(32.W)))
    launchVrs1 := 0.U.asTypeOf(launchVrs1)
    for (unit <- 0 until unitCount) {
      launchVrs1(unit) := Mux1H(
        (0 until ratio).map { s =>
          (slot === s.U) -> regReq.bits.vrs1Data(unit * ratio + s)
        }
      )
    }

    val eru = Module(new DayanFastERU)
    eru.io.functionId := Mux(
      regReq.bits.cmd.groupOp === ERUGroupOp.Exp2,
      DayanFastERU.Exp2Function.U,
      DayanFastERU.RcpFunction.U
    )
    eru.io.fpIn := launchVrs1
    eru.io.valid := launchValid

    val returnAddr = ShiftRegister(regReq.bits.cmd.dstAddr, DayanFastERU.Latency)
    val returnSlot = ShiftRegister(slot, DayanFastERU.Latency)
    val expectedReturnValid =
      ShiftRegister(launchValid, DayanFastERU.Latency, false.B, true.B)
    val returnValid = eru.io.outValid
    when(returnValid || expectedReturnValid) {
      assert(returnValid === expectedReturnValid, "ERU result valid latency mismatch")
    }
    when(returnValid) {
      for (unit <- 0 until unitCount) {
        regResp.bits.data(laneIdx(unit, returnSlot)) := eru.io.out(unit)
      }
    }

    regResp.valid := false.B
    when(returnValid && returnSlot === (ratio - 1).U) {
      regResp.valid := true.B
      regResp.bits.addr := returnAddr
    }

    io.resp := regResp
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
    val lastSlot = slot === (ratio - 1).U
    val canAccept = !regReq.valid || lastSlot
    val acceptReq = io.req.valid && canAccept
    val incomingIsBF16ToMXFP8 = io.req.bits.cmd.groupOp === ConvertGroupOp.BF16ToMXFP8

  
    when(io.req.valid) {
      assert(canAccept, "Group5 received request while busy")
    }
    when(acceptReq) {
      regReq.bits := io.req.bits
      regReq.valid := true.B
      slot := 0.U
    }.elsewhen(regReq.valid) {
      when(lastSlot) {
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
    val heldIsBF16ToMXFP8 = regReq.bits.cmd.groupOp === ConvertGroupOp.BF16ToMXFP8
    val usesLanePipeline = isS32ToFP32 || isFP32ToS32 || isFP16ToFP32 ||
      isBF16ToFP32 || isFP32ToFP16 || isFP32ToBF16
    val supportedOp = usesLanePipeline || heldIsBF16ToMXFP8
    when(regReq.valid) {
      assert(supportedOp, "Convert operation is not implemented")
      assert(regReq.bits.cmd.rm <= 4.U, "Convert rounding mode is reserved")
    }

    val laneLaunchValid = regReq.valid && usesLanePipeline
    val launchSlot = slot
    val launchLast = laneLaunchValid && lastSlot

    val laneLatency = PipelinedFloatConvertLane.latency
    val returnValid = ShiftRegister(laneLaunchValid, laneLatency, false.B, true.B)
    val returnSlot = ShiftRegister(launchSlot, laneLatency)
    val returnLast = ShiftRegister(launchLast, laneLatency)
    val returnOp = ShiftRegister(regReq.bits.cmd.groupOp, laneLatency)
    val returnAddr = ShiftRegister(regReq.bits.cmd.dstAddr, laneLatency)

    val launchVrs1 = Wire(Vec(unitCount, UInt(32.W)))
    for (unit <- 0 until unitCount) {
      launchVrs1(unit) := Mux1H(
        (0 until ratio).map { s =>
          val lane = unit * ratio + s
          val packedWord = regReq.bits.vrs1Data(lane & ~1)
          val packedHalf = if ((lane & 1) == 0) packedWord else packedWord(31, 16).pad(32)
          val laneInput = Mux(isFP16ToFP32 || isBF16ToFP32,
            packedHalf, regReq.bits.vrs1Data(lane))
          (launchSlot === s.U) -> laneInput
        }
      )
    }
    val convertLanes = Seq.fill(unitCount)(Module(new PipelinedFloatConvertLane))
    for (unit <- 0 until unitCount) {
      convertLanes(unit).io.enable := laneLaunchValid
      convertLanes(unit).io.in := launchVrs1(unit)
      convertLanes(unit).io.mode := regReq.bits.cmd.rm
    }

    val bf16ToMXFP8 = Module(new CvtBF16_MXFP8)
    bf16ToMXFP8.io.in := io.req.bits.vrs1Data.asUInt
    bf16ToMXFP8.io.mode := io.req.bits.cmd.rm
    bf16ToMXFP8.io.func := 0.U
    val resultLatency = FlexVecTiming.convertResultLatency(ratio)
    val laneAlignLatency = resultLatency - FlexVecTiming.laneConvertResultLatency(ratio)
    val mxfp8AlignLatency = resultLatency - CvtLatency.BF16ToMXFP8
    require(laneAlignLatency >= 0)
    require(mxfp8AlignLatency >= 0)
    val mxfp8Result = if (mxfp8AlignLatency == 0) {
      bf16ToMXFP8.io.out
    } else {
      ShiftRegister(bf16ToMXFP8.io.out, mxfp8AlignLatency)
    }
    val mxfp8Issue = acceptReq && incomingIsBF16ToMXFP8
    val mxfp8ReturnValid = ShiftRegister(mxfp8Issue, resultLatency, false.B, true.B)
    val mxfp8ReturnAddr = ShiftRegister(io.req.bits.cmd.dstAddr, resultLatency)

    val returnIsNarrow =
      returnOp === ConvertGroupOp.FP32ToFP16 ||
      returnOp === ConvertGroupOp.FP32ToBF16

    when(returnValid) {
      when(returnIsNarrow) {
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

    val alignedLaneResp = if (laneAlignLatency == 0) regResp else Pipe(regResp, laneAlignLatency)
    io.resp := alignedLaneResp
    when(mxfp8ReturnValid) {
      assert(!alignedLaneResp.valid, "MXFP8 and lane conversion results collided")
      io.resp.valid := true.B
      io.resp.bits.addr := mxfp8ReturnAddr
      io.resp.bits.data := 0.U.asTypeOf(io.resp.bits.data)
      for (word <- 0 until 8) {
        io.resp.bits.data(word) := mxfp8Result(32 * word + 31, 32 * word)
      }
      io.resp.bits.data(8) := mxfp8Result(263, 256)
    }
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

    // group1: shared pipelined FP add/sub core
    private val fpaddsubDef = Definition(new FPAddSubGroup(params))
    val fpaddsub = Instance(fpaddsubDef).io
    fpaddsub.req.bits := io.req.bits
    fpaddsub.req.valid := groupValid(FlexVecALUGroup.FPAddSubId)
    io.writeData(FlexVecALUGroup.FPAddSubId) := fpaddsub.resp

    // group2: shared FP32/U24/S24 multiplier core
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

    // group4: shared SFU core
    private val sfuDef = Definition(new SFUGroup(params))
    val sfu = Instance(sfuDef).io
    sfu.req.bits := io.req.bits
    sfu.req.valid := groupValid(FlexVecALUGroup.SFUId)
    io.writeData(FlexVecALUGroup.SFUId) := sfu.resp

    // group5: shared conversion lanes and MXFP8 pipeline
    private val convertDef = Definition(new ConvertGroup(params))
    val convert = Instance(convertDef).io
    convert.req.bits := io.req.bits
    convert.req.valid := groupValid(FlexVecALUGroup.ConvertId)
    io.writeData(FlexVecALUGroup.ConvertId) := convert.resp

    // group6: eight-lane fast exp2/reciprocal pipeline, shared at eruRatio.
    private val eruDef = Definition(new ERUGroup(params))
    val eru = Instance(eruDef).io
    eru.req.bits := io.req.bits
    eru.req.valid := groupValid(FlexVecALUGroup.ERUId)
    io.writeData(FlexVecALUGroup.ERUId) := eru.resp
}
