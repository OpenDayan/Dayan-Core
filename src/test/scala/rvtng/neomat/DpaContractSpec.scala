/*
 * NeoMat Chisel test metadata
 * Tier: General
 * Covers: measured DPA latency, operand phases, supported recurrence, native K
 * packing, collector order/spacing, column skew and idle wake/drain.
 * Notes: Raw DPA instances deliberately keep their OWN default dpLatency.
 * The contract predicts observations; it cannot retime the device under test.
 */
package rvtng.neomat

import chisel3._
import org.scalatest.flatspec.AnyFlatSpec
import rvtng.fpmath.DPArray.{DPArray, DPArrayTop}

class DpaColumnAlignmentProbe extends Module {
  val offsets = Seq(0, 1, 3, 5)
  val io = IO(new Bundle {
    val data = Input(Vec(4, UInt(32.W)))
    val valid = Input(Vec(4, UInt(16.W)))
    val transmit = Input(Vec(4, Bool()))
    val outData = Output(Vec(4, UInt(32.W)))
    val outValid = Output(Vec(4, UInt(16.W)))
    val outTransmit = Output(Vec(4, Bool()))
  })
  for (col <- offsets.indices) {
    val (data, valid, transmit) = MatDpaColumnAlignment(
      io.data(col), io.valid(col), io.transmit(col), offsets.max - offsets(col))
    io.outData(col) := data
    io.outValid(col) := valid
    io.outTransmit(col) := transmit
  }
}

class DpaContractSpec extends AnyFlatSpec with rvtng.IsolatedChiselSim {
  behavior of "The unchanged DPA interface contract"

  it should "match real seven-stage data, per-format K packing, scale phase and supported recurrence" in {
    simulate(new DPArray(rows = 1, cols = 1, fracWidth = 32)) { dut =>
      // Independent snapshots of the raw interface, not generation parameters.
      assert(dut.io.out_exp(0)(0).getWidth == 10)
      assert(dut.io.out_frac(0)(0).getWidth == 32 + 4)
      assert(dut.io.in_a(0).flatten.size == 16)
      assert(dut.io.in_a(0)(0)(0).getWidth == 32)
      assert(dut.io.in_u8_scale_a(0).getWidth == 9)
      assert(dut.io.in_acc_idx.getWidth == 2)

      case class Op(mode: Int, bank: Int, clear: Boolean, scale: Int, factor: Int)
      // Issue all four banks consecutively, with gaps between some cohorts.
      // Every bank is exercised at the supported recurrence boundary as well
      // as after long idle periods. Each result is checked on its exact cycle.
      val inputs = scala.collection.mutable.Map.empty[Int, Op]
      var start = 3
      for (round <- 0 until 12) {
        for (bank <- 0 until 4) {
          inputs(start + bank) = Op((round + bank) % 4, bank, round == 0,
            (round + bank) % 3, 1 + (round % 2))
        }
        start += DpaContract.supportedAccIssueInterval + (if (round % 3 == 2) 11 else 0)
      }
      val sums = Array.fill(4)(0.0)
      val expected = inputs.toSeq.sortBy(_._1).map { case (cycle, op) =>
        val elements = Seq(16, 32, 128, 128)(op.mode)
        val scale = if (op.mode == 0) 1.0 else math.pow(2.0, op.scale)
        val dot = elements * op.factor * scale
        sums(op.bank) = (if (op.clear) 0.0 else sums(op.bank)) + dot
        (cycle + DpaContract.resultLatency) -> (sums(op.bank), op.clear)
      }.toMap

      def word(op: Op, left: Boolean): BigInt = {
        val factor = if (left) op.factor else 1
        op.mode match {
          case 0 => BigInt(1024) | (BigInt(factor - 1) << 16)
          case 1 => BigInt(0x8080) | (BigInt(factor - 1) << 16) | (BigInt(factor - 1) << 22)
          case 2 => BigInt(if (factor == 1) "22222222" else "44444444", 16)
          case 3 => BigInt(if (factor == 1) "11111111" else "22222222", 16)
        }
      }
      for (cycle <- 0 until expected.keys.max + 20) {
        val op = inputs.get(cycle)
        val selected = op.getOrElse(Op(0, 0, false, 0, 1))
        dut.io.in_valid.poke(op.nonEmpty.B)
        dut.io.in_mode_tf32.poke((selected.mode == 0).B)
        dut.io.in_mode_fp14.poke((selected.mode == 1).B)
        dut.io.in_mode_4bit.poke((selected.mode >= 2).B)
        dut.io.in_mode_a_is_fp4.poke((selected.mode == 2).B)
        dut.io.in_mode_b_is_fp4.poke((selected.mode == 2).B)
        dut.io.in_mode_a_is_s4.poke((selected.mode == 3).B)
        dut.io.in_mode_b_is_s4.poke((selected.mode == 3).B)
        dut.io.in_acc_idx.poke(selected.bank.U)
        dut.io.in_acc_clear.poke(selected.clear.B)
        val u8Scale = inputs.get(cycle - DpaContract.u8ScaleOffset).map(_.scale).getOrElse(5)
        val u4Scale = inputs.get(cycle - DpaContract.u4ScaleOffset).map(_.scale).getOrElse(5)
        dut.io.in_u8_scale_a(0).poke(u8Scale.S)
        dut.io.in_u8_scale_b(0).poke(0.S)
        for (pair <- 0 until 8) {
          dut.io.in_u4_scale_a(0)(pair).poke(u4Scale.S)
          dut.io.in_u4_scale_b(0)(pair).poke(0.S)
          for (member <- 0 until 2) {
            dut.io.in_a(0)(pair)(member).poke((if (op.nonEmpty) word(selected, true) else BigInt(0)).U)
            dut.io.in_b(0)(pair)(member).poke((if (op.nonEmpty) word(selected, false) else BigInt(0)).U)
          }
        }
        val want = expected.get(cycle)
        assert(dut.io.out_valid(0)(0).peek().litToBoolean == want.nonEmpty,
          s"result valid moved at cycle=$cycle, expected=$want")
        want.foreach { case (value, clear) =>
          val exp = dut.io.out_exp(0)(0).peekValue().asBigInt.toInt
          val frac = dut.io.out_frac(0)(0).peekValue().asBigInt
          val actual = frac.toDouble * math.pow(2.0, exp - 34)
          assert(actual == value, s"cycle=$cycle expected=$value actual=$actual")
          dut.io.out_clear(0)(0).expect(clear.B)
        }
        dut.clock.step()
      }
    }
  }

  // The fourth shape exercises >1 cycle of column compensation independently
  // of MAT's current C-word packing restriction; it does not enable 4x12 MAT.
  for ((m, n) <- Seq((16, 8), (8, 8), (4, 8), (4, 12))) {
    it should s"preserve $m x $n collector timing, slots, bubbles, dummy tokens and idle wake" in {
      val hw = DpaHardwareParams(m, n, 32)
      simulate(new DPArrayTop(cM = m, cN = n, cK = 32,
        bM = hw.bM, bN = hw.bN, fracWidth = hw.fracWidth, numRegs = hw.numRegs)) { dut =>
        case class Token(batch: Int, slot: Int, real: Boolean)
        case class Result(rowGroup: Int, token: Token)
        val inputs = scala.collection.mutable.Map.empty[Int, Token]
        val expected = Array.fill(hw.tileCols)(scala.collection.mutable.Map.empty[Int, Result])
        var nextStart = 4
        for (batch <- 0 until 6) {
          // The last two cohorts wait past clock-gate shutdown before a real
          // or dummy fourth token. Neither may emit an early/stretched event.
          val offsets = batch match {
            case 2 => Seq(0, 3, 15, 16)
            case 4 | 5 => Seq(0, 1, 2, 30)
            case _ => Seq(0, 1, 2, 3)
          }
          val times = offsets.map(nextStart + _)
          val mask = Seq(15, 5, 10, 1, 15, 7)(batch)
          val tokens = (0 until 4).map(slot => Token(batch, slot, (mask & (1 << slot)) != 0))
          times.zip(tokens).foreach { case (time, token) => inputs(time) = token }
          for (col <- 0 until hw.tileCols; block <- 0 until hw.tileRows * 4) {
            val slot = block % 4
            val relative = if (block < 4) times(slot) else times.last + block - 3
            val time = relative + DpaContract.resultLatency +
              (hw.tileRows - 1) * DpaContract.rowHopCycles + DpaContract.columnOutputOffset(col) + 1
            expected(col)(time) = Result(hw.tileRows - 1 - block / 4, tokens(slot))
          }
          nextStart = times.last + DpaContract.collectorTailCycles(hw) + 1 +
            (if (batch == 1 || batch == 2) 48 else 0)
        }
        def aFrac(row: Int, token: Token): Int = 1024 + token.batch * 128 + row * 16
        def bFrac(col: Int, token: Token): Int = 1024 + token.slot * 128 + col * 8
        for (cycle <- 0 until expected.flatMap(_.keys).max + 48) {
          val token = inputs.get(cycle)
          dut.io.in_valid.poke(token.exists(_.real).B)
          dut.io.in_writeback.poke(token.exists(_.real).B)
          dut.io.in_dummy_writeback.poke(token.exists(t => !t.real).B)
          dut.io.in_acc_idx.poke(token.map(_.slot).getOrElse(0).U)
          dut.io.in_acc_clear.poke(true.B)
          dut.io.in_mode_tf32.poke(true.B)
          dut.io.in_mode_fp14.poke(false.B)
          dut.io.in_mode_4bit.poke(false.B)
          dut.io.in_mode_a_is_fp4.poke(false.B)
          dut.io.in_mode_b_is_fp4.poke(false.B)
          dut.io.in_mode_a_is_s4.poke(false.B)
          dut.io.in_mode_b_is_s4.poke(false.B)
          for (row <- 0 until m) {
            val a = inputs.get(cycle - DpaContract.aInputOffset(row, hw)).filter(_.real)
            dut.io.in_u8_scale_a(row).poke(0.S)
            for (pair <- 0 until 8) {
              dut.io.in_scale_a(row)(pair).poke(0.S)
              for (member <- 0 until 2)
                dut.io.in_a(row)(pair)(member).poke(
                  (if (pair == 0 && member == 0) a.map(aFrac(row, _)).getOrElse(0) else 0).U)
            }
          }
          for (col <- 0 until n) {
            val b = inputs.get(cycle - DpaContract.bInputOffset(col, hw)).filter(_.real)
            dut.io.in_u8_scale_b(col).poke(0.S)
            for (pair <- 0 until 8) {
              dut.io.in_scale_b(col)(pair).poke(0.S)
              for (member <- 0 until 2)
                dut.io.in_b(col)(pair)(member).poke(
                  (if (pair == 0 && member == 0) b.map(bFrac(col, _)).getOrElse(0) else 0).U)
            }
          }
          for (col <- 0 until hw.tileCols) {
            val want = expected(col).get(cycle)
            assert(dut.io.out_transmit_valid(col).peek().litToBoolean == want.nonEmpty,
              s"$m x $n cycle=$cycle col=$col collector event moved, expected=$want")
            want.foreach { result =>
              for (r <- 0 until hw.bM; c <- 0 until hw.bN) {
                dut.io.out_valid(col)(r)(c).expect(result.token.real.B)
                if (result.token.real) {
                  val row = result.rowGroup * hw.bM + r
                  val column = col * hw.bN + c
                  val value = aFrac(row, result.token).toDouble * bFrac(column, result.token) / (1024 * 1024)
                  val exp = dut.io.out_exp(col)(r)(c).peekValue().asBigInt.toInt
                  val frac = dut.io.out_frac(col)(r)(c).peekValue().asBigInt
                  val actual = frac.toDouble * math.pow(2.0, exp - 34)
                  assert(actual == value,
                    s"cycle=$cycle col=$col row=$row slot=${result.token.slot} expected=$value actual=$actual")
                  dut.io.out_clear(col)(r)(c).expect(true.B)
                }
              }
            }
          }
          dut.clock.step()
        }
      }
    }
  }

  it should "align independently arriving columns through zero, two, four and five FF stages" in {
    simulate(new DpaColumnAlignmentProbe) { dut =>
      val offsets = Seq(0, 1, 3, 5)
      val events = Map(2 -> 0xffff, 3 -> 0, 7 -> 0x55aa, 8 -> 0xffff, 19 -> 0)
      for (cycle <- 0 until 32) {
        for (col <- 0 until 4) {
          val source = cycle - offsets(col)
          dut.io.data(col).poke((100 * source.max(0) + col).U)
          dut.io.valid(col).poke(events.getOrElse(source, 0).U)
          dut.io.transmit(col).poke(events.contains(source).B)
        }
        val source = cycle - offsets.max
        for (col <- 0 until 4) {
          dut.io.outTransmit(col).expect(events.contains(source).B)
          dut.io.outValid(col).expect(events.getOrElse(source, 0).U)
          if (events.contains(source)) dut.io.outData(col).expect((100 * source + col).U)
        }
        dut.clock.step()
      }
    }
  }
}
