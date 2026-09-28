/*
 * NeoMat Chisel test metadata
 * Tier: General
 * Covers: multiplier-free Conv A address iteration, dilation, stride, padding,
 *         address wrapping, and tail blocks.
 */
package rvtng.neomat

import chisel3._
import org.scalatest.flatspec.AnyFlatSpec

import scala.util.Random

class ConvAddressGenSpec extends AnyFlatSpec with rvtng.IsolatedChiselSim {
  private val params = MatTaskParams(
    addrWidth = 32,
    tcsr = MatTcsrParams(mnkWidth = 8),
    sM = 2,
    sN = 2,
    sK = 4,
    cM = 4,
    cN = 4,
    cK = 8
  )

  private final case class AddressTask(
      addr: BigInt,
      dataType: BigInt,
      hiStride: Int,
      wiStride: Int,
      taskHi: Int,
      taskWi: Int,
      taskCi: Int,
      taskHk: Int,
      taskWk: Int,
      taskHo: Int,
      taskWo: Int,
      strideH: Int,
      strideW: Int,
      dilationH: Int,
      dilationW: Int,
      padU: Int,
      padL: Int
  )

  private final case class Expected(
      addr: BigInt,
      stride: BigInt,
      hiValid: Boolean,
      wiValidMask: BigInt
  )

  private val fourBitTypes = Set(
    NeoMatDataType.fp4.litValue,
    NeoMatDataType.mxfp4.litValue,
    NeoMatDataType.sint4.litValue
  )
  private val addrMask = (BigInt(1) << params.addrWidth) - 1

  private def init(dut: MatAProducerTaskGen): Unit = {
    dut.reset.poke(true.B)
    dut.io.cmdIn.valid.poke(false.B)
    dut.io.cmdOut.ready.poke(true.B)
    dut.io.ackIn.poke(false.B)
    dut.io.ackOut.ready.poke(true.B)
    dut.io.releaseIn.poke(false.B)
    dut.clock.step(2)
    dut.reset.poke(false.B)
  }

  private def pokeTask(dut: MatAProducerTaskGen, task: AddressTask): Unit = {
    val cmd = dut.io.cmdIn.bits
    cmd.dataType.poke(task.dataType.U)
    cmd.bf16.poke((task.dataType == NeoMatDataType.bf16.litValue).B)
    cmd.addr.poke(task.addr.U)
    cmd.scaleBaseAddr.poke(0.U)
    cmd.scaleBlockStride.poke(0.U)
    cmd.hiStride.poke(task.hiStride.U)
    cmd.wiStride.poke(task.wiStride.U)
    cmd.swizzle.poke(0.U)
    cmd.uramRange.lo.poke(0.U)
    cmd.uramRange.hi.poke(0xff.U)
    cmd.taskHi.poke((task.taskHi - 1).U)
    cmd.taskWi.poke((task.taskWi - 1).U)
    cmd.taskCi.poke((task.taskCi - 1).U)
    cmd.taskHk.poke((task.taskHk - 1).U)
    cmd.taskWk.poke((task.taskWk - 1).U)
    cmd.taskHo.poke((task.taskHo - 1).U)
    cmd.taskWo.poke((task.taskWo - 1).U)
    cmd.strideH.poke(task.strideH.U)
    cmd.strideW.poke(task.strideW.U)
    cmd.dilationH.poke(task.dilationH.U)
    cmd.dilationW.poke(task.dilationW.U)
    cmd.strideDilationH.poke((task.dilationH * task.hiStride).U)
    cmd.strideDilationW.poke((task.dilationW * task.wiStride).U)
    cmd.padU.poke(task.padU.U)
    cmd.padL.poke(task.padL.U)
  }

  private def expected(task: AddressTask): Seq[Expected] = {
    val wideK = fourBitTypes.contains(task.dataType)
    val bf16 = task.dataType == NeoMatDataType.bf16.litValue
    val ciStep = if (bf16) params.cK / 2 else params.cK * (if (wideK) 4 else 1)
    val ciBlock = params.sK * ciStep
    val wBlock = params.sM * params.cM
    val stride = BigInt(task.strideW) * task.wiStride
    val result = collection.mutable.ArrayBuffer.empty[Expected]

    for {
      r <- 0 until task.taskHk
      s <- 0 until task.taskWk
      h <- 0 until task.taskHo
      ciTile <- 0 until task.taskCi by ciBlock
      wTile <- 0 until task.taskWo by wBlock
      subCi <- 0 until math.min(ciBlock, task.taskCi - ciTile) by ciStep
      subW <- 0 until math.min(wBlock, task.taskWo - wTile) by params.cM
    } {
      val hiBase = h * task.strideH + r * task.dilationH
      val wiBase = (wTile + subW) * task.strideW + s * task.dilationW
      val hi = hiBase - task.padU
      val hiValid = hiBase >= task.padU && hi < task.taskHi
      val wiValidMask = (0 until params.cM).foldLeft(BigInt(0)) { (mask, lane) =>
        val laneWiBase = wiBase + lane * task.strideW
        val laneWi = laneWiBase - task.padL
        if (hiValid && laneWiBase >= task.padL && laneWi < task.taskWi)
          mask | (BigInt(1) << lane)
        else mask
      }
      val ciByteOffset = if (bf16) (ciTile + subCi) * 2
        else (ciTile + subCi) / (if (wideK) 2 else 1)
      val affineAddr = task.addr +
        BigInt(hi) * task.hiStride +
        BigInt(wiBase - task.padL) * task.wiStride +
        ciByteOffset
      val safeAddr = task.addr + ciByteOffset
      result += Expected(
        addr = (if (wiValidMask != 0) affineAddr else safeAddr) & addrMask,
        stride = stride & addrMask,
        hiValid = hiValid,
        wiValidMask = wiValidMask
      )
    }
    result.toSeq
  }

  private def runTask(dut: MatAProducerTaskGen, task: AddressTask): Unit = {
    val reference = expected(task)
    pokeTask(dut, task)
    dut.io.cmdIn.valid.poke(true.B)
    while (!dut.io.cmdIn.ready.peek().litToBoolean) dut.clock.step()
    dut.clock.step()
    dut.io.cmdIn.valid.poke(false.B)

    var index = 0
    var cycles = 0
    val limit = reference.length + params.MNKWidth + 32
    while (index < reference.length && cycles < limit) {
      val outputValid = dut.io.cmdOut.valid.peek().litToBoolean
      dut.io.releaseIn.poke(outputValid.B)
      if (outputValid) {
        val want = reference(index)
        withClue(s"leaf $index of task $task: ") {
          dut.io.cmdOut.bits.addr.expect(want.addr.U)
          dut.io.cmdOut.bits.stride.expect(want.stride.U)
          dut.io.cmdOut.bits.zeroPad.hiValid.expect(want.hiValid.B)
          dut.io.cmdOut.bits.zeroPad.wiValidMask.expect(want.wiValidMask.U)
        }
        index += 1
      }
      dut.clock.step()
      cycles += 1
    }
    dut.io.releaseIn.poke(false.B)
    assert(index == reference.length,
      s"received $index of ${reference.length} leaves for task $task")
  }

  behavior of "MatAProducerTaskGen address iteration"

  it should "match a multi-dimensional stride, dilation, padding, and tail sequence" in {
    simulate(new MatAProducerTaskGen(params)) { dut =>
      init(dut)
      runTask(dut, AddressTask(
        addr = addrMask - 23,
        dataType = NeoMatDataType.fp8E4M3.litValue,
        hiStride = 173,
        wiStride = 19,
        taskHi = 7,
        taskWi = 17,
        taskCi = 41,
        taskHk = 2,
        taskWk = 2,
        taskHo = 2,
        taskWo = 11,
        strideH = 2,
        strideW = 3,
        dilationH = 2,
        dilationW = 2,
        padU = 3,
        padL = 5
      ))
    }
  }

  it should "match randomized affine sequences without functional multipliers" in {
    simulate(new MatAProducerTaskGen(params)) { dut =>
      init(dut)
      val random = new Random(0xc0aaddL)
      val dataTypes = Seq(
        NeoMatDataType.bf16.litValue,
        NeoMatDataType.fp8E4M3.litValue,
        NeoMatDataType.mxfp4.litValue,
        NeoMatDataType.sint4.litValue
      )

      for (iteration <- 0 until 32) {
        runTask(dut, AddressTask(
          addr = if ((iteration & 1) == 0)
            addrMask - random.nextInt(128) else BigInt(random.nextInt()) & addrMask,
          dataType = dataTypes(iteration % dataTypes.length),
          hiStride = 17 + random.nextInt(1024),
          wiStride = 3 + random.nextInt(192),
          taskHi = 1 + random.nextInt(8),
          taskWi = 1 + random.nextInt(20),
          taskCi = 1 + random.nextInt(96),
          taskHk = 1 + random.nextInt(2),
          taskWk = 1 + random.nextInt(2),
          taskHo = 1 + random.nextInt(2),
          taskWo = 1 + random.nextInt(12),
          strideH = 1 + random.nextInt(3),
          strideW = 1 + random.nextInt(4),
          dilationH = 1 + random.nextInt(3),
          dilationW = 1 + random.nextInt(4),
          padU = random.nextInt(9),
          padL = random.nextInt(13)
        ))
      }
    }
  }
}
