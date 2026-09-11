package rvtng.neouram

import _root_.circt.stage.ChiselStage
import chisel3._
import chisel3.experimental.hierarchy.{Definition, Instance}
import chisel3.util._

import rvtng.utils.RVTPerfPlacer

import xs.utils.sram._
import xs.utils.mbist.MbistPipeline

class PartialURAM(params: URAMParms, channels: Seq[URAMChannelParms])
    extends Module {
  val io = IO(new Bundle {
    val ifs = MixedVec(channels.map(iter => Flipped(new URAMIf(iter))))
  })

  private val useDpiBackend = params.implTarget == "EMU" || params.implTarget == "FASTSIM"

  if (useDpiBackend) {
    print("Generating URAM using DPI Backend...\n")
  } else {
    print("Generating URAM using XS-SRAM Backend...\n")
  }

  // 生成 SyncBar
  val maxSrcId = channels.map(_.portCount).reduce(_ + _)
  private val srcIdWidth = log2Ceil(maxSrcId)
  var curSrcId: Int = 0
  val syncBars = channels.zipWithIndex.map{ case (channel, idx) => {
    val syncBar = Module(new SyncBarV2(channel, curSrcId, srcIdWidth)).io
    curSrcId = curSrcId + channel.portCount
    syncBar.reqIn <> io.ifs(idx).a
    syncBar.respOut <> io.ifs(idx).d
    syncBar
  }}

  // 计算每个 Channel 对应的 Ports 数量，轮转按 [Ports] 为粒度跳转执行
  val rrArgs = channels.map(iter => iter.portCount)

  // 生成轮转中，最不优先的 Port ID
  val leastPriorityPortId = RegInit(0.U(srcIdWidth.W))
  val rrCounter = RegInit(0.U(log2Ceil(rrArgs.length).W))
  when(rrCounter =/= (rrArgs.length - 1).U) {
    rrCounter := rrCounter + 1.U
    leastPriorityPortId := leastPriorityPortId + VecInit(rrArgs.map(_.U))(rrCounter)
  } .otherwise {
    rrCounter := 0.U
    leastPriorityPortId := 0.U
  }

  // srcId 位宽
  print("URAM Generated With " + curSrcId.toString() + " Ports \n")
  val syncReq = syncBars
    .map(_.reqOut)
    .foldLeft(Seq.empty[Vec[DecoupledIO[URAMInternReq]]])((l, r) => l ++ r)
  val syncReqQosThresholds = syncBars
    .map(_.reqOutQosThresholds)
    .foldLeft(Seq.empty[Vec[UInt]])((l, r) => l ++ r)
  val syncReqDelay =
    syncReq.map(x => VecInit(x.map(y => RegEnable(y.bits, y.valid))))
  val syncRespSel =
    syncBars.map(_.respSel).foldLeft(Seq.empty[Vec[UInt]])((l, r) => l ++ r)
  val syncRespIn = syncBars
    .map(_.respIn)
    .foldLeft(Seq.empty[Vec[DecoupledIO[URAMInternResp]]])((l, r) => l ++ r)
  require(syncReq.length == curSrcId)

  // Sync --REQ--> SRAM 的握手信号
  val syncReqReady = Wire(Vec(curSrcId, Vec(params.uramBank, Bool())))

  syncReq.zip(syncReqReady).foreach {
    case (reqs, readyVec) => {
      // reqs 共占据 reqs.length 个连续 Bank，且其中第 m 个端口，对应 reqs.length * k + m, 0 <= k < params.uramBank 号 Bank。
      val readys = readyVec
        .asTypeOf(Vec(params.uramBank / reqs.length, UInt(reqs.length.W)))
        .reduceTree(_ | _)
        .asBools
      reqs.zip(readys).foreach {
        case (req, ready) => {
          req.ready := ready
        }
      }
    }
  }

  // SRAM 实例化
  // URAM (2-Cycle Latency) Generation
  // for(b <- 0 until params.uramBank) {
  private val bankDepth = params.uramBankSize / params.uramWord
  private val arbDef = Definition(new AtomicArbiter(new URAMInternReq(params, srcIdWidth), curSrcId))
  val sramResp = VecInit.tabulate(params.uramBank) { b =>
    {
      // MultiStageArbiter，对有效输入做仲裁
      // val arb = Module(new MultiStageArbiter(new URAMInternReq(params, srcIdWidth), stages, curSrcId)).io
      val arbInst = Instance(arbDef)
      arbInst.suggestName(s"arb_$b")
      val arb = arbInst.io
      arb.inGrantSel := leastPriorityPortId
      arb.in.zip(arb.inQosThresholds)
        .zip(syncReqDelay)
        .zip(arb.inDelay)
        .zip(syncReq.zip(syncReqQosThresholds))
        .zipWithIndex
        .foreach {
          case (((((arbi, arbQosThresholds), reqDelays), arbd), (reqs, reqQosThresholds)), idx) => {
            val log2PortBank = log2Ceil(reqs.length)
            val selIdx = b.U(log2PortBank - 1, 0)
            val selReq = reqs(selIdx)
            val selReqQosThresholds = reqQosThresholds(selIdx)
            val selReqDelay = reqDelays(selIdx)
            val hit = selReq.bits.address(
              params.log2Bank + params.log2Word - 1,
              log2PortBank + params.log2Word
            ) === b.U(params.log2Bank - 1, log2PortBank)
            arbi.bits := selReq.bits
            arbd := selReqDelay
            arbi.valid := selReq.valid && hit
            arbQosThresholds := selReqQosThresholds
            syncReqReady(idx)(b) := arbi.ready && hit
          }
        }

      // 连接有效输入（EMU / FASTSIM 模式使用 DPI）
      val rawResp = Wire(Valid(new URAMInternResp(params, srcIdWidth)))
      RVTPerfPlacer(s"uramBankRd${b}", arb.out.fire && !arb.out.bits.writeEnable)
      RVTPerfPlacer(s"uramBankWr${b}", arb.out.fire && arb.out.bits.writeEnable)
      val bankAddr = arb.out.bits.address(params.addrWidth - 1, params.log2Bank + params.log2Word)
      chisel3.assert(!arb.out.fire || bankAddr < bankDepth.U, s"URAM bank $b address out of range")
      if (useDpiBackend) {
        val dpiram = Module(
          new DPIRAM(
            bankDepth,
            params.uramWord * 8,
            b
          )
        )
        dpiram.en := arb.out.fire
        dpiram.we := arb.out.bits.writeEnable
        dpiram.be := arb.out.bits.byteEnable
        dpiram.wdata := arb.out.bits.data
        dpiram.addr := bankAddr
        rawResp.bits.data := dpiram.rdata
      } else {
        val sram = Module(
          new SRAMTemplate(
            gen = UInt(8.W),
            set = bankDepth,
            way = params.uramWord,
            singlePort = true,
            holdRead = false,
            hasMbist = true,
            useBitmask = false
          )
        )
        sram.io.r.req.valid := arb.out.valid && !arb.out.bits.writeEnable
        sram.io.w.req.valid := arb.out.valid && arb.out.bits.writeEnable
        sram.io.w.req.bits(
          arb.out.bits.data.asTypeOf(Vec(params.uramWord, UInt(8.W))),
          bankAddr,
          arb.out.bits.byteEnable
        )
        sram.io.r.req.bits(bankAddr)
        rawResp.bits.data := RegEnable(
          sram.io.r.resp.data.asUInt,
          sram.io.r.resp.valid
        )
      }

      // Arbiter 之后为无阻塞逻辑
      arb.out.ready := 1.B
      rawResp.valid := RegNext(RegNext(arb.out.fire, false.B), false.B)
      rawResp.bits.src := RegNext(RegNext(arb.out.bits.src))
      rawResp
    }
  }

  // 创建 MBIST 层次
  if (!useDpiBackend) {
    MbistPipeline.PlaceMbistPipeline(3, "RVT_URAM", true)
  }

  sramResp.zipWithIndex.foreach {
    case (rawResp, b) => {
      val respSelRange = VecInit(syncRespSel.map(iter => {
        val log2PortBank = log2Ceil(iter.length)
        val selIdx = b.U(log2PortBank - 1, 0)
        iter(selIdx)
      }))
      val sel = respSelRange(rawResp.bits.src)
      // 检查丢拍的 assert
      chisel3.assert(!rawResp.valid || sel === b.U)
    }
  }

  syncRespIn.zip(syncRespSel).foreach {
    case (resps, sels) => {
      val log2PortBank = log2Ceil(resps.length)
      resps.zip(sels).zipWithIndex.foreach {
        case ((resp, sel), index) => {
          val realSel = sel(params.log2Bank - 1, log2PortBank)
          chisel3.assert(index.U(log2PortBank.W) === sel(log2PortBank - 1, 0))
          // 构建输入范围
          val selRange =
            VecInit.tabulate(params.uramBank / (1 << log2PortBank))(i => {
              val r = Wire(new Bundle {
                val valid = Bool()
                val bits = new URAMInternResp(params, srcIdWidth)
              })
              r.valid := sramResp(i * (1 << log2PortBank) + index).valid
              r.bits := sramResp(i * (1 << log2PortBank) + index).bits
              r
            })
          resp.valid := selRange(realSel).valid
          resp.bits := selRange(realSel).bits
        }
      }
    }
  }

}

class PartialURAMHarness extends Module {
  val m = Module(new PartialURAM(
    URAMParms(),
    Seq(
      // Mat A
      URAMChannelParms(portCount = 8, portBytes = 32, writeable = false),
      // Mat B
      URAMChannelParms(portCount = 8, portBytes = 32, writeable = false),
      // Mat C Load + Store
      URAMChannelParms(portCount = 1, portBytes = 32, readable = false),
      URAMChannelParms(portCount = 1, portBytes = 32, writeable = false),

      // DMA Load
      URAMChannelParms(portCount = 2, portBytes = 32, writeable = false),
      // DMA Store
      URAMChannelParms(portCount = 2, portBytes = 32, readable = false),

      // Vec Load A
      URAMChannelParms(portCount = 1, portBytes = 32, writeable = false),

      // Vec Load B
      URAMChannelParms(portCount = 1, portBytes = 32, writeable = false),

      // Vec Store CE
      URAMChannelParms(portCount = 2, portBytes = 32, readable = false),

      // Direct Load/Store
      URAMChannelParms(portCount = 1, portBytes = 64)
    )
  ))
  val io = IO(m.io.cloneType)
  io <> m.io
}

object PartialURAM extends App {
  def apply(uramIfs: Seq[URAMIf]): Module = {
    uramIfs.foreach(iter =>
      require(iter.params.uramParams == uramIfs(0).params.uramParams)
    )
    val m = Module(
      new PartialURAM(
        uramIfs(0).params.uramParams,
        uramIfs.map(_.params)
      )
    )
    m.io.ifs.zip(uramIfs).foreach { case (s, m) => s <> m }
    m
  }
}
