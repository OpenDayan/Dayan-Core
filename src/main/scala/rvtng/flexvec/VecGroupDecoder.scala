package rvtng.flexvec

import chisel3._
import chisel3.util._

object VecGroupAluGroup {
    val muxMinMaxCompare = FlexVecALUGroup.MuxMinMaxCompare
    val fpAddSub = FlexVecALUGroup.FPAddSub
    val multiply = FlexVecALUGroup.Multiply
    val integer = FlexVecALUGroup.Integer
    val sfu = FlexVecALUGroup.SFU
    val convert = FlexVecALUGroup.Convert
    val eru = FlexVecALUGroup.ERU
    val none = 7.U(3.W)

    val int = integer
    val fp = multiply
    val mux = muxMinMaxCompare
    val cmp = muxMinMaxCompare
    val lsu = none
    val shuffle = none
}

object VecGroupSubOp {
    val none = 0.U(6.W)

    val lsuRegularLoad = 0.U(6.W)
    val lsuRegularStore = 1.U(6.W)
    val lsuSparseIndexed = 2.U(6.W)
    val lsuSparseDyn = 3.U(6.W)

    val shiftBase = 8.U(6.W)
    val intBase = 16.U(6.W)
    val fpBase = 24.U(6.W)
    val shuffleBase = 32.U(6.W)
    val muxBase = 40.U(6.W)
    val cmpBase = 48.U(6.W)
    val sfuBase = 56.U(6.W)
    // The six-bit sub-op namespace is full. SFU, Convert, and ERU share the
    // last range and remain unambiguous through aluGroup.
    val convertBase = sfuBase
    val eruBase = sfuBase

    val mux2 = MuxMinMaxCompareOp.Mux2
    val intCmp = MuxMinMaxCompareOp.IntCmp
    val floatCmp = MuxMinMaxCompareOp.FloatCmp
    val fpAdd = FPAddSubGroupOp.Add
    val fpSub = FPAddSubGroupOp.Sub
    val fpMul = MultiplyGroupOp.FP32Mul
    val uintMul24 = MultiplyGroupOp.UIntMul24
    val intMul24 = MultiplyGroupOp.IntMul24
}

object VecRegularLoadDecode {
    private val regularLoadOp6 = "b010000".U

    private def isOneOf(value: UInt, encodings: Seq[Int]): Bool =
        VecInit(encodings.map(encoding => value === encoding.U)).asUInt.orR

    def isRegularLoad(inst: VecInst): Bool = inst.op6 === regularLoadOp6

    def isGlobalToScalar(inst: VecInst): Bool =
        isRegularLoad(inst) && inst.raw(22, 18) === 0.U &&
            inst.raw(17) && inst.raw(16, 12) === 0.U

    def isMemoryToScalar(inst: VecInst): Bool =
        isRegularLoad(inst) && inst.raw(22, 17) === 0.U &&
            (inst.subfunc3 === "b110".U || inst.subfunc3 === "b111".U)

    def isToScalar(inst: VecInst): Bool =
        isMemoryToScalar(inst) || isGlobalToScalar(inst)

    def isMasked(inst: VecInst): Bool =
        isRegularLoad(inst) && !isToScalar(inst) &&
            isOneOf(inst.raw(24, 20), Seq(1, 3, 5, 7, 9, 10))

    def isBroadcast(inst: VecInst): Bool =
        (isMasked(inst) && isOneOf(inst.raw(24, 20), Seq(5, 7, 9, 10))) ||
            (!isMasked(inst) && isOneOf(inst.subfunc3, Seq(2, 3, 4, 5)))

    def fromUram(inst: VecInst): Bool =
        (isMasked(inst) && isOneOf(inst.raw(24, 20), Seq(1, 5))) ||
            (!isMasked(inst) && !isGlobalToScalar(inst) &&
                isOneOf(inst.subfunc3, Seq(0, 2, 6)))

    def fromSparse(inst: VecInst): Bool =
        (isMasked(inst) && isOneOf(inst.raw(24, 20), Seq(3, 7))) ||
            (!isMasked(inst) && isOneOf(inst.subfunc3, Seq(1, 3, 7)))

    def fromScalar(inst: VecInst): Bool =
        (isMasked(inst) && inst.raw(24, 20) === 10.U) ||
            (!isMasked(inst) && inst.subfunc3 === 4.U)

    def isLocalBroadcast(inst: VecInst): Bool =
        isRegularLoad(inst) && isBroadcast(inst) && !fromUram(inst) && !fromSparse(inst)

    def isLocalUnmaskedBroadcast(inst: VecInst): Bool =
        isLocalBroadcast(inst) && !isMasked(inst)

    def isLocalMaskedBroadcast(inst: VecInst): Bool =
        isLocalBroadcast(inst) && isMasked(inst)

    def usesIterator(inst: VecInst): Bool =
        isRegularLoad(inst) && !isMasked(inst) &&
            (fromUram(inst) || fromSparse(inst) ||
                (isToScalar(inst) && !isGlobalToScalar(inst)))
}

object VecRegularStoreDecode {
    private val regularStoreOp6 = "b010001".U

    def isRegularStore(inst: VecInst): Bool = inst.op6 === regularStoreOp6

    def isMasked(inst: VecInst): Bool =
        isRegularStore(inst) &&
            (inst.raw(25, 22) === "b0001".U || inst.raw(25, 22) === "b0010".U)

    def toSparse(inst: VecInst): Bool =
        Mux(isMasked(inst), inst.raw(25, 22) === "b0010".U,
            inst.subfunc3 === 1.U || inst.subfunc3 === 3.U)

    def fromScalar(inst: VecInst): Bool =
        isRegularStore(inst) && !isMasked(inst) &&
            (inst.subfunc3 === 2.U || inst.subfunc3 === 3.U)
}

object VecSparseDecode {
    def isIndexedAtomic(inst: VecInst): Bool =
        inst.op6 >= "b010100".U && inst.op6 <= "b010111".U

    def isDynamicAtomic(inst: VecInst): Bool =
        (inst.op6 === "b011000".U &&
            (inst.raw(11, 10) === 2.U || inst.raw(11, 10) === 3.U)) ||
        (inst.op6 === "b011001".U &&
            (inst.raw(11, 10) === 0.U || inst.raw(11, 10) === 1.U))

    def isAtomic(inst: VecInst): Bool =
        isIndexedAtomic(inst) || isDynamicAtomic(inst)

    def isUnmaskedAtomic(inst: VecInst): Bool =
        isAtomic(inst) && inst.vb
}

class VecGroupDecodedInst extends Bundle {
    val isScalar = Bool()
    val isScalarBranch = Bool()
    val unit = UInt(2.W)
    val aluGroup = UInt(3.W)
    val subOp = UInt(6.W)
    val aluOp = UInt(4.W)
    val src1Valid = Bool()
    val src1 = UInt(5.W)
    val src2Valid = Bool()
    val src2 = UInt(5.W)
    val writesVec = Bool()
    val writesScalar = Bool()
    val writeQueue = UInt(1.W)
    val variableLatency = Bool()
    val fixedLatency = UInt(8.W)
}

class VecGroupDecoder(params: VecParams) extends Module {
    val io = IO(new Bundle {
        val inst = Input(new VecInst)
        val decoded = Output(new VecGroupDecodedInst)
    })

    private val inst = io.inst
    private val op6 = inst.op6
    private val isRegularLoad = op6 === "b010000".U
    private val isRegularStore = op6 === "b010001".U
    private val isSparseIndexed = op6 >= "b010010".U && op6 <= "b010111".U
    private val isSparseDyn = op6 === "b011000".U || op6 === "b011001".U
    private val isShuffle = op6 === "b011111".U
    private val isVectorUnary = op6 === "b100000".U
    private val isVectorShift =
        isVectorUnary && inst.unary_unit === VecUnaryUnit.Shift &&
        inst.shift_op >= 1.U && inst.shift_op <= 3.U
    private val isVectorSfuClass =
        isVectorUnary && inst.unary_unit === VecUnaryUnit.Special &&
        inst.unary_subclass === VecUnarySubclass.SFU
    private val isVectorPreciseSfu =
        isVectorSfuClass && !inst.unary_precision && inst.unary_op <= SFUGroupOp.Sqrt
    private val isVectorFastSfu =
        isVectorSfuClass && inst.unary_precision && inst.unary_op <= ERUGroupOp.Rcp
    private val isVectorSfu = isVectorPreciseSfu || isVectorFastSfu
    private val isVectorConvert =
        isVectorUnary && inst.unary_unit === VecUnaryUnit.Special &&
        inst.unary_subclass === VecUnarySubclass.Convert && inst.convert_op <= ConvertGroupOp.BF16ToMXFP8 &&
        inst.convert_rm <= 4.U
    private val isVectorInt = op6 === "b100001".U
    private val isVectorIntBitwise = isVectorInt && inst.func8(7, 4) === 1.U
    private val isVectorUIntMul24 = isVectorInt && inst.func8 === 0x06.U
    private val isVectorIntMul24 = isVectorInt && inst.func8 === 0x07.U
    private val isVectorMul24 = isVectorUIntMul24 || isVectorIntMul24
    private val isVectorIntMaxMin =
        isVectorInt && inst.func8 >= 0x08.U && inst.func8 <= 0x0b.U
    private val isVectorFpClass = op6 === "b100010".U
    private val fpFunc5 = inst.raw(14, 10)
    private val isVectorFpAddSub =
        isVectorFpClass && (fpFunc5 === 0.U || fpFunc5 === 1.U)
    private val isVectorFpMul = isVectorFpClass && fpFunc5 === 2.U
    private val isVectorFpMaxMin =
        isVectorFpClass && (fpFunc5 === 4.U || fpFunc5 === 5.U)
    private val isVectorFp = isVectorFpAddSub || isVectorFpMul || isVectorFpMaxMin
    private val isMuxCmp = op6 === "b100011".U
    private val muxCmpKind = inst.mux_cmp_kind

    private val regularLoadToScalar = VecRegularLoadDecode.isToScalar(inst)
    private val regularLoadMasked = VecRegularLoadDecode.isMasked(inst)
    private val regularLoadUsesShuffle = VecRegularLoadDecode.isLocalBroadcast(inst)
    private val regularStoreFromScalar = VecRegularStoreDecode.fromScalar(inst)
    private val sparseIndexedWritesVec = isSparseIndexed && op6 === "b010010".U
    private val sparseDynStore =
        isSparseDyn && !inst.raw(26) && inst.raw(11, 10) === 1.U && !inst.vb
    private val sparseDynWritesVec =
        isSparseDyn && !sparseDynStore && !VecSparseDecode.isDynamicAtomic(inst)
    private val muxCmpWritesVec = isMuxCmp && muxCmpKind === 0.U
    private val cmpWritesScalar = isMuxCmp && (muxCmpKind === 1.U || muxCmpKind === 2.U)

    private val src1Valid = WireDefault(false.B)
    private val src1 = WireDefault(0.U(5.W))
    private val src2Valid = WireDefault(false.B)
    private val src2 = WireDefault(0.U(5.W))
    when(isRegularLoad && regularLoadMasked) {
        src1Valid := true.B
        src1 := inst.vrs1
    }.elsewhen(isRegularStore && !regularStoreFromScalar) {
        src1Valid := true.B
        src1 := inst.vrs1
    }.elsewhen(isSparseIndexed || isSparseDyn) {
        src1Valid := true.B
        src1 := inst.vrs1
        src2Valid := true.B
        src2 := inst.vrs2
    }.elsewhen(isShuffle) {
        src1Valid := true.B
        src1 := inst.vrs1
    }.elsewhen(isVectorShift || isVectorSfu || isVectorConvert) {
        src1Valid := true.B
        src1 := inst.vrs1_low
    }.elsewhen(isVectorInt || isVectorFp || isMuxCmp) {
        src1Valid := true.B
        src1 := inst.vrs1
        src2Valid := true.B
        src2 := inst.vrs2
    }

    private val group = WireDefault(VecGroupAluGroup.none)
    private val subOp = WireDefault(VecGroupSubOp.none)
    private val aluOp = WireDefault(0.U(4.W))
    private val latency = WireDefault(0.U(8.W))
    when(regularLoadUsesShuffle) {
        group := VecGroupAluGroup.none
        subOp := VecGroupSubOp.shuffleBase | 4.U
        latency := FlexVecTiming.shuffleResultLatency(params.laneWidth).U
    }.elsewhen(isRegularLoad) {
        group := VecGroupAluGroup.none
        subOp := VecGroupSubOp.lsuRegularLoad
    }.elsewhen(isRegularStore) {
        group := VecGroupAluGroup.none
        subOp := VecGroupSubOp.lsuRegularStore
    }.elsewhen(isSparseIndexed) {
        group := VecGroupAluGroup.none
        subOp := VecGroupSubOp.lsuSparseIndexed
    }.elsewhen(isSparseDyn) {
        group := VecGroupAluGroup.none
        subOp := VecGroupSubOp.lsuSparseDyn
    }.elsewhen(isShuffle) {
        group := VecGroupAluGroup.none
        subOp := VecGroupSubOp.shuffleBase | inst.subfunc3
        latency := FlexVecTiming.shuffleResultLatency(params.laneWidth).U
    }.elsewhen(isVectorShift) {
        group := VecGroupAluGroup.integer
        subOp := VecGroupSubOp.shiftBase | inst.shift_op
        aluOp := MuxLookup(inst.shift_op, IntegerGroupOp.VSll)(Seq(
            1.U -> IntegerGroupOp.VSll,
            2.U -> IntegerGroupOp.VSra,
            3.U -> IntegerGroupOp.VSrl
        ))
        latency := FlexVecTiming.integerResultLatency(params.integerRatio).U
    }.elsewhen(isVectorFastSfu) {
        group := VecGroupAluGroup.eru
        subOp := VecGroupSubOp.eruBase | inst.unary_op(2, 0)
        aluOp := inst.unary_op(3, 0)
        latency := FlexVecTiming.eruResultLatency(params.eruRatio).U
    }.elsewhen(isVectorPreciseSfu) {
        group := VecGroupAluGroup.sfu
        subOp := VecGroupSubOp.sfuBase | inst.unary_op(2, 0)
        aluOp := inst.unary_op(3, 0)
        latency := FlexVecTiming.sfuResultLatency(params.sfuRatio).U
    }.elsewhen(isVectorConvert) {
        group := VecGroupAluGroup.convert
        subOp := VecGroupSubOp.convertBase | inst.convert_op
        aluOp := inst.convert_op
        latency := FlexVecTiming.convertResultLatency(params.convertRatio).U
    }.elsewhen(isVectorIntBitwise) {
        group := VecGroupAluGroup.integer
        subOp := VecGroupSubOp.intBase | inst.func8(5, 0)
        aluOp := IntegerGroupOp.VvBitwise
        latency := FlexVecTiming.integerResultLatency(params.integerRatio).U
    }.elsewhen(isVectorMul24) {
        group := VecGroupAluGroup.multiply
        subOp := VecGroupSubOp.intBase | inst.func8(5, 0)
        aluOp := Mux(isVectorIntMul24, MultiplyGroupOp.IntMul24, MultiplyGroupOp.UIntMul24)
        latency := FlexVecTiming.multiplyResultLatency(params.multiplyRatio).U
    }.elsewhen(isVectorIntMaxMin) {
        group := VecGroupAluGroup.muxMinMaxCompare
        subOp := VecGroupSubOp.intBase | inst.func8(5, 0)
        aluOp := Mux(inst.func8(1),
            MuxMinMaxCompareOp.IntMaxMin, MuxMinMaxCompareOp.UIntMaxMin)
        latency := FlexVecTiming.muxMinMaxResultLatency(params.muxMinMaxRatio).U
    }.elsewhen(isVectorInt) {
        group := VecGroupAluGroup.integer
        subOp := VecGroupSubOp.intBase | inst.func8(5, 0)
        aluOp := inst.func8(3, 0)
        latency := FlexVecTiming.integerResultLatency(params.integerRatio).U
    }.elsewhen(isVectorFpMul) {
        group := VecGroupAluGroup.multiply
        subOp := VecGroupSubOp.fpBase | inst.func8(5, 3)
        aluOp := MultiplyGroupOp.FP32Mul
        latency := FlexVecTiming.multiplyResultLatency(params.multiplyRatio).U
    }.elsewhen(isVectorFpMaxMin) {
        group := VecGroupAluGroup.muxMinMaxCompare
        subOp := VecGroupSubOp.fpBase | inst.func8(5, 3)
        aluOp := MuxMinMaxCompareOp.FloatMaxMin
        latency := FlexVecTiming.muxMinMaxResultLatency(params.muxMinMaxRatio).U
    }.elsewhen(isVectorFpAddSub) {
        group := VecGroupAluGroup.fpAddSub
        subOp := VecGroupSubOp.fpBase | inst.func8(5, 3)
        aluOp := inst.func8(5, 3)
        latency := FlexVecTiming.fpAddSubResultLatency(params.fpAddSubRatio).U
    }.elsewhen(isMuxCmp && muxCmpWritesVec) {
        group := VecGroupAluGroup.muxMinMaxCompare
        subOp := VecGroupSubOp.muxBase | muxCmpKind
        aluOp := muxCmpKind
        latency := FlexVecTiming.muxMinMaxResultLatency(params.muxMinMaxRatio).U
    }.elsewhen(cmpWritesScalar) {
        group := VecGroupAluGroup.muxMinMaxCompare
        subOp := VecGroupSubOp.cmpBase | muxCmpKind
        aluOp := muxCmpKind
        latency := FlexVecTiming.compareReservationLatency.U
    }

    io.decoded.isScalar := op6 === "b111110".U || op6 === "b111111".U ||
        VecRegularLoadDecode.isGlobalToScalar(inst)
    io.decoded.isScalarBranch := op6 === "b111111".U
    io.decoded.unit := Mux(regularLoadUsesShuffle || isShuffle, VecGroupIssueUnit.shuffle,
        Mux((isRegularLoad && !VecRegularLoadDecode.isGlobalToScalar(inst)) ||
            isRegularStore || isSparseIndexed || isSparseDyn,
            VecGroupIssueUnit.lsu, VecGroupIssueUnit.subCore))
    io.decoded.aluGroup := group
    io.decoded.subOp := subOp
    io.decoded.aluOp := aluOp
    io.decoded.src1Valid := src1Valid
    io.decoded.src1 := src1
    io.decoded.src2Valid := src2Valid
    io.decoded.src2 := src2
    io.decoded.writesVec :=
        (isRegularLoad && !regularLoadToScalar) ||
        sparseIndexedWritesVec ||
        sparseDynWritesVec ||
        isShuffle || isVectorShift || isVectorSfu || isVectorConvert || isVectorInt || isVectorFp || muxCmpWritesVec
    io.decoded.writesScalar := cmpWritesScalar || regularLoadToScalar
    io.decoded.writeQueue := inst.vb.asUInt
    io.decoded.variableLatency :=
        (isRegularLoad && !regularLoadToScalar && !regularLoadUsesShuffle) ||
            sparseIndexedWritesVec || sparseDynWritesVec
    io.decoded.fixedLatency := Mux(io.decoded.variableLatency || (!io.decoded.writesVec && !io.decoded.writesScalar), 0.U, latency)
}
