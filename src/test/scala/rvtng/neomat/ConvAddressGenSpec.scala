/*
 * NeoMat Chisel test metadata
 * Tier: General
 * Covers: conv input coordinate translation, lane addresses, and zero-padding masks.
 * Notes: Keep as a compact address-generation contract; avoid duplicating producer-level coverage here.
 */
package rvtng.neomat

import chisel3._
import chisel3.simulator.scalatest.ChiselSim
import org.scalatest.flatspec.AnyFlatSpec

import scala.util.Random

class ConvAddressGenProbe(params: MatParams) extends Module {
  val io = IO(new Bundle {
    val cmd = Input(new ConvAProducerTaskGenCmd(params))
    val state = Input(new ConvAProducerLoopState(params))
    val out = Output(new ConvAAddressInfo(params))
  })

  io.out := ConvAddressGen.aLoad(params, io.cmd, io.state)
}

class ConvAddressGenSpec extends AnyFlatSpec with rvtng.IsolatedChiselSim {
  private val params = MatParams(
    addrWidth = 32,
    MNKWidth = 8,
    sM = 2,
    sN = 2,
    sK = 4,
    cM = 4,
    cN = 4,
    cK = 8
  )

  private def pokeCmd(
    dut: ConvAddressGenProbe,
    addr: BigInt = 0,
    hiStride: BigInt = 64,
    wiStride: BigInt = 8,
    taskHi: BigInt = 16,
    taskWi: BigInt = 16,
    strideH: BigInt = 1,
    strideW: BigInt = 1,
    dilationH: BigInt = 1,
    dilationW: BigInt = 1,
    padU: BigInt = 0,
    padL: BigInt = 0,
    dataType: BigInt = 0
  ): Unit = {
    dut.io.cmd.dataType.poke(dataType.U)
    dut.io.cmd.bf16.poke(false.B)
    dut.io.cmd.addr.poke(addr.U)
    dut.io.cmd.hiStride.poke(hiStride.U)
    dut.io.cmd.wiStride.poke(wiStride.U)
    dut.io.cmd.swizzle.poke(0.U)
    dut.io.cmd.taskHi.poke(taskHi.U)
    dut.io.cmd.taskWi.poke(taskWi.U)
    dut.io.cmd.taskCi.poke(32.U)
    dut.io.cmd.taskHk.poke(4.U)
    dut.io.cmd.taskWk.poke(4.U)
    dut.io.cmd.taskHo.poke(8.U)
    dut.io.cmd.taskWo.poke(8.U)
    dut.io.cmd.strideH.poke(strideH.U)
    dut.io.cmd.strideW.poke(strideW.U)
    dut.io.cmd.dilationH.poke(dilationH.U)
    dut.io.cmd.dilationW.poke(dilationW.U)
    dut.io.cmd.padU.poke(padU.U)
    dut.io.cmd.padL.poke(padL.U)
  }

  private def pokeState(
    dut: ConvAddressGenProbe,
    r: BigInt = 0,
    s: BigInt = 0,
    h: BigInt = 0,
    ciTile: BigInt = 0,
    wTile: BigInt = 0,
    subCiTile: BigInt = 0,
    subWTile: BigInt = 0
  ): Unit = {
    dut.io.state.r.poke(r.U)
    dut.io.state.s.poke(s.U)
    dut.io.state.h.poke(h.U)
    dut.io.state.ciTile.poke(ciTile.U)
    dut.io.state.wTile.poke(wTile.U)
    dut.io.state.subCiTile.poke(subCiTile.U)
    dut.io.state.subWTile.poke(subWTile.U)
  }

  behavior of "ConvAddressGen"

  it should "map an in-range tile with all lanes valid" in {
    simulate(new ConvAddressGenProbe(params)) { dut =>
      pokeCmd(
        dut,
        addr = 1000,
        hiStride = 64,
        wiStride = 8,
        taskHi = 16,
        taskWi = 64,
        strideH = 2,
        strideW = 3,
        dilationH = 1,
        dilationW = 2,
        padU = 0,
        padL = 0
      )
      pokeState(dut, r = 1, s = 2, h = 3, ciTile = 4, wTile = 5, subCiTile = 1, subWTile = 2)
      dut.clock.step()

      dut.io.out.hiBase.expect(7.U)
      dut.io.out.wiBase.expect(25.U)
      dut.io.out.hi.expect(7.U)
      dut.io.out.wi.expect(25.U)
      dut.io.out.hiValid.expect(true.B)
      dut.io.out.wiValidMask.expect("b1111".U)
      dut.io.out.tileValid.expect(true.B)
      dut.io.out.addr.expect(1653.U)
      dut.io.out.stride.expect(8.U)
      dut.io.out.laneAddr(0).expect(1653.U)
      dut.io.out.laneAddr(1).expect(1677.U)
      dut.io.out.laneAddr(2).expect(1701.U)
      dut.io.out.laneAddr(3).expect(1725.U)
    }
  }

  it should "clear left-padded lanes in the width-valid mask" in {
    simulate(new ConvAddressGenProbe(params)) { dut =>
      pokeCmd(dut, addr = 0, hiStride = 64, wiStride = 8, taskHi = 8, taskWi = 8, padL = 2)
      pokeState(dut)
      dut.clock.step()

      dut.io.out.hiValid.expect(true.B)
      dut.io.out.wiValidMask.expect("b1100".U)
      dut.io.out.tileValid.expect(true.B)
      dut.io.out.wi.expect(0.U)
    }
  }

  it should "invalidate the tile when hi is out of range" in {
    simulate(new ConvAddressGenProbe(params)) { dut =>
      pokeCmd(dut, addr = 0, hiStride = 64, wiStride = 8, taskHi = 2, taskWi = 8, padU = 5)
      pokeState(dut)
      dut.clock.step()

      dut.io.out.hiBase.expect(0.U)
      dut.io.out.hi.expect(0.U)
      dut.io.out.hiValid.expect(false.B)
      dut.io.out.wiValidMask.expect(0.U)
      dut.io.out.tileValid.expect(false.B)
    }
  }

  it should "advance lane addresses linearly for valid lanes" in {
    simulate(new ConvAddressGenProbe(params)) { dut =>
      pokeCmd(dut, addr = 4096, hiStride = 128, wiStride = 16, taskHi = 16, taskWi = 16, dilationH = 0, dilationW = 0)
      pokeState(dut)
      dut.clock.step()

      dut.io.out.wiValidMask.expect("b1111".U)
      dut.io.out.laneAddr(0).expect(4096.U)
      dut.io.out.laneAddr(1).expect(4112.U)
      dut.io.out.laneAddr(2).expect(4128.U)
      dut.io.out.laneAddr(3).expect(4144.U)
    }
  }

  it should "match randomized stride dilation padding and modulo address cases" in {
    simulate(new ConvAddressGenProbe(params)) { dut =>
      val random = new Random(0xc0aaddL)
      val addrMask = (BigInt(1) << params.addrWidth) - 1
      val fourBitTypes = Set(
        NeoMatDataType.fp4.litValue,
        NeoMatDataType.mxfp4.litValue,
        NeoMatDataType.sint4.litValue)
      val dataTypes = Seq(
        NeoMatDataType.fp8E4M3.litValue,
        NeoMatDataType.mxfp4.litValue,
        NeoMatDataType.sint4.litValue)

      for (iteration <- 0 until 192) {
        val addr = if ((iteration & 1) == 0)
          addrMask - random.nextInt(128) else BigInt(random.nextInt()) & addrMask
        val hiStride = 17 + random.nextInt(1024)
        val wiStride = 3 + random.nextInt(192)
        val taskHi = 1 + random.nextInt(12)
        val taskWi = 1 + random.nextInt(20)
        val strideH = 1 + random.nextInt(3)
        val strideW = 1 + random.nextInt(4)
        val dilationH = 1 + random.nextInt(3)
        val dilationW = 1 + random.nextInt(4)
        val padU = random.nextInt(9)
        val padL = random.nextInt(13)
        val dataType = dataTypes(iteration % dataTypes.size)
        val r = random.nextInt(4)
        val s = random.nextInt(4)
        val h = random.nextInt(5)
        val ciTile = random.nextInt(16)
        val wTile = random.nextInt(12)
        val subCiTile = random.nextInt(8)
        val subWTile = random.nextInt(7)

        pokeCmd(
          dut,
          addr = addr,
          hiStride = hiStride,
          wiStride = wiStride,
          taskHi = taskHi,
          taskWi = taskWi,
          strideH = strideH,
          strideW = strideW,
          dilationH = dilationH,
          dilationW = dilationW,
          padU = padU,
          padL = padL,
          dataType = dataType)
        pokeState(
          dut,
          r = r,
          s = s,
          h = h,
          ciTile = ciTile,
          wTile = wTile,
          subCiTile = subCiTile,
          subWTile = subWTile)
        dut.clock.step()

        val hiBase = h * strideH + r * dilationH
        val wiBase = (wTile + subWTile) * strideW + s * dilationW
        val hiGePad = hiBase >= padU
        val hi = if (hiGePad) hiBase - padU else 0
        val hiValid = hiGePad && hi < taskHi
        val ciIndex = ciTile + subCiTile
        val ciByteOffset = if (fourBitTypes.contains(dataType)) ciIndex / 2 else ciIndex
        val laneWiBases = (0 until params.cM).map { lane =>
          (wTile + subWTile + lane) * strideW + s * dilationW
        }
        val laneOffsets = laneWiBases.map(wi => math.max(0, wi - padL))
        val laneValid = laneWiBases.zip(laneOffsets).map { case (wiBaseForLane, wi) =>
          hiValid && wiBaseForLane >= padL && wi < taskWi
        }
        val mask = laneValid.zipWithIndex.foldLeft(BigInt(0)) {
          case (value, (true, lane)) => value | (BigInt(1) << lane)
          case (value, _) => value
        }
        val laneAddresses = laneOffsets.map { wi =>
          (addr + hi * hiStride + wi * wiStride + ciByteOffset) & addrMask
        }

        withClue(s"random address case $iteration: ") {
          dut.io.out.hiBase.expect(hiBase.U)
          dut.io.out.wiBase.expect(wiBase.U)
          dut.io.out.hi.expect(hi.U)
          dut.io.out.wi.expect(math.max(0, wiBase - padL).U)
          dut.io.out.hiValid.expect(hiValid.B)
          dut.io.out.wiValidMask.expect(mask.U)
          dut.io.out.tileValid.expect((hiValid && mask != 0).B)
          dut.io.out.addr.expect(laneAddresses.head.U)
          dut.io.out.stride.expect(wiStride.U)
          laneAddresses.zipWithIndex.foreach { case (laneAddr, lane) =>
            dut.io.out.laneAddr(lane).expect(laneAddr.U)
          }
        }
      }
    }
  }
}
