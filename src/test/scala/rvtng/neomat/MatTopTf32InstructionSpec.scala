package rvtng.neomat

import chisel3._
import org.scalatest.flatspec.AnyFlatSpec

import scala.collection.mutable

/** Instruction-boundary numerical checks with a byte-addressed URAM response model. */
class MatTopTf32InstructionSpec extends AnyFlatSpec with rvtng.IsolatedChiselSim {
  private case class Response(due: Int, id: BigInt, words: Seq[BigInt])

  private class Driver(dut: MatTopMatCommandHarness) {
    val memory = mutable.Map.empty[Int, Int].withDefaultValue(0)
    private val pending = dut.io.uramIfs.map(_ => mutable.Queue.empty[Response]).toSeq
    var cycle = 0
    var finishes = 0
    var admissions = 0
    val requests = Array.fill(6)(0)
    var writtenBytes = 0

    dut.io.instReq.valid.poke(false.B)
    dut.io.instReq.bits.instWord.poke(0.U)
    dut.io.instReq.bits.rs1Data.poke(0.U)
    dut.io.instReq.bits.rs2Data.poke(0.U)
    dut.io.instReq.bits.rdData.poke(0.U)
    dut.io.instResp.ready.poke(true.B)
    dut.io.sbComp.ready.poke(true.B)
    dut.io.uramIfs.foreach { ch =>
      ch.a.ready.poke(false.B)
      ch.d.valid.poke(false.B)
      ch.d.bits.id.poke(0.U)
      ch.d.bits.data.foreach(_.foreach(_.poke(0.U)))
    }

    def put(address: Int, value: BigInt, bytes: Int): Unit =
      for (i <- 0 until bytes) memory(address + i) = ((value >> (8 * i)) & 255).toInt

    def get(address: Int, bytes: Int): BigInt =
      (0 until bytes).foldLeft(BigInt(0))((v, i) => v | (BigInt(memory(address + i)) << (8 * i)))

    def tick(): Unit = {
      for ((ch, index) <- dut.io.uramIfs.zipWithIndex) {
        // Independent request stalls and response latency; an offered response
        // stays at the queue head until the DUT accepts it.
        ch.a.ready.poke((pending(index).size < 8 && (cycle + index) % 7 != 2).B)
        val response = pending(index).headOption.filter(_.due <= cycle)
        ch.d.valid.poke(response.nonEmpty.B)
        response.foreach { r =>
          ch.d.bits.id.poke(r.id.U)
          ch.d.bits.data.foreach(_.zip(r.words).foreach { case (port, word) => port.poke(word.U) })
        }
      }
      if (dut.io.finish.peek().litToBoolean) finishes += 1
      if (dut.taskGenCmdValid.peek().litToBoolean && dut.taskGenCmdReady.peek().litToBoolean)
        admissions += 1
      for ((ch, index) <- dut.io.uramIfs.zipWithIndex) {
        if (ch.d.valid.peek().litToBoolean && ch.d.ready.peek().litToBoolean)
          pending(index).dequeue()
        if (ch.a.valid.peek().litToBoolean && ch.a.ready.peek().litToBoolean) {
          requests(index) += 1
          val words = ch.a.bits.port.map { port =>
            if (!port.valid.peek().litToBoolean) BigInt(0)
            else {
              val address = port.bits.address.peek().litValue.toInt
              val mask = port.bits.byteEnable.peek().litValue
              assert(address % ch.params.portBytes == 0, s"unaligned request at $address")
              assert(mask != 0, s"access checker suppressed channel $index at $address")
              if (ch.params.writeable) {
                val data = port.bits.data.get.peek().litValue
                for (byte <- 0 until ch.params.portBytes if mask.testBit(byte)) {
                  memory(address + byte) = ((data >> (8 * byte)) & 255).toInt
                  writtenBytes += 1
                }
                BigInt(0)
              } else {
                (0 until ch.params.portBytes).foldLeft(BigInt(0)) { (word, byte) =>
                  if (mask.testBit(byte)) word | (BigInt(memory(address + byte)) << (8 * byte))
                  else word
                }
              }
            }
          }.toSeq
          pending(index).enqueue(Response(cycle + 2 + index % 3, ch.a.bits.id.peek().litValue, words))
        }
      }
      dut.clock.step()
      cycle += 1
    }

    def send(word: BigInt, rs1: BigInt = 0, rs2: BigInt = 0, rd: BigInt = 0): Unit = {
      dut.io.instReq.bits.instWord.poke(word.U)
      dut.io.instReq.bits.rs1Data.poke(rs1.U)
      dut.io.instReq.bits.rs2Data.poke(rs2.U)
      dut.io.instReq.bits.rdData.poke(rd.U)
      dut.io.instReq.valid.poke(true.B)
      val deadline = cycle + 1000
      while (!dut.io.instReq.ready.peek().litToBoolean && cycle < deadline) tick()
      assert(dut.io.instReq.ready.peek().litToBoolean, "instruction admission timed out")
      tick()
      dut.io.instReq.valid.poke(false.B)
    }

    def configure(m: Int, n: Int, k: Int, dataType: Int, elementBytes: Int,
                  bElementBytes: Int = 0): Unit = {
      for ((offset, value) <- Seq(
        3 -> (m - 1), 7 -> (n - 1), 0 -> (k - 1),
        8 -> (k * elementBytes), 12 -> (k * (if (bElementBytes == 0) elementBytes else bElementBytes)), 13 -> (n * 4),
        15 -> 0, 16 -> 0, 17 -> 0, 18 -> dataType)) {
        send(NeoMatTestSupport.matCsrInstWord(0, offset), rd = value)
      }
      for (_ <- 0 until 12) tick()
    }

    def execute(mma: Boolean): Int = {
      val start = cycle
      val expectedFinishes = finishes + 1
      send(NeoMatTestSupport.matTaskInstWord(0, mma), rs1 = 0x1000, rs2 = 0x8000, rd = 0x10000)
      while (finishes < expectedFinishes && cycle < start + 10000) tick()
      assert(finishes == expectedFinishes, s"MAT completion timed out at cycle $cycle")
      for (_ <- 0 until 20) tick()
      assert(finishes == expectedFinishes, "duplicate MAT completion")
      assert(pending.forall(_.isEmpty), "completion left outstanding memory responses")
      cycle - start
    }
  }

  private def paired(a: Int, b: Int): Int = 0x8000 | (b << 6) | a

  // Test values are small binary fractions, exactly representable in both formats.
  private def encode16(value: Float, bf16: Boolean): Int = {
    val bits = java.lang.Float.floatToRawIntBits(value)
    if (bf16) bits >>> 16
    else if (value == 0.0f) 0
    else ((bits >>> 16) & 0x8000) | ((((bits >>> 23) & 255) - 127 + 15) << 10) |
      ((bits >>> 13) & 0x3ff)
  }

  behavior of "MatTop TF32 instruction path"

  for (cM <- Seq(4, 16)) {
    val params = MatParams(cM = cM, cN = 8, sM = 2, sN = 2, sK = 2)
    lazy val compiled = {
      NeomatSramTestUtils.resetSramProtoDefinitions()
      compileCached(s"neomat-tf32-instructions-${cM}x8", new MatTopMatCommandHarness(params))
    }

    it should s"check direct TF32 MM and MMA admission and numerical results on ${cM}x8" in {
      compiled.run("raw-tf32-numeric") { dut =>
        val driver = new Driver(dut)
        val m = 2 * cM
        val n = 16
        val k = 32
        // Use FP32 containers with zero low mantissa bits, so TF32 truncation
        // or rounding cannot change these exactly representable test values.
        def encode(value: Float, base: Int): BigInt =
          if (base == 0x10) BigInt(java.lang.Float.floatToRawIntBits(value).toLong & 0xffffffffL)
          else BigInt(encode16(value, bf16 = base == 0x12))
        for ((name, aType, bType) <- Seq(
          ("TF32/TF32", 0x10, 0x10),
          ("TF32/BF16", 0x10, 0x12),
          ("BF16/TF32", 0x12, 0x10),
          ("TF32/FP16", 0x10, 0x11),
          ("FP16/TF32", 0x11, 0x10))) {
          // Preserve all ten TF32 fraction bits on each operand side. The
          // other operand selects K lanes across both 32-byte response halves
          // and both reduction groups, avoiding accumulation-rounding ambiguity.
          def fullPrecision(index: Int, kk: Int): Float =
            (if ((index + kk) % 3 == 0) -1 else 1) *
              (1024 + (index * 73 + kk * 29) % 1024) / 1024.0f
          def selector(index: Int, kk: Int): Float =
            if (kk == (index * 7) % k) (if (index % 2 == 0) 1.0f else -1.0f) else 0.0f
          def a(row: Int, kk: Int): Float =
            if (aType == 0x10) fullPrecision(row, kk) else selector(row, kk)
          def b(col: Int, kk: Int): Float =
            if (aType == 0x10) selector(col, kk) else fullPrecision(col, kk)
          val aBytes = if (aType == 0x10) 4 else 2
          val bBytes = if (bType == 0x10) 4 else 2
          for (row <- 0 until m; kk <- 0 until k)
            driver.put(0x1000 + (row * k + kk) * aBytes, encode(a(row, kk), aType), aBytes)
          for (col <- 0 until n; kk <- 0 until k)
            driver.put(0x8000 + (col * k + kk) * bBytes, encode(b(col, kk), bType), bBytes)
          for (i <- 0 until m * n) driver.put(0x10000 + i * 4, BigInt("42f60000", 16), 4)
          driver.configure(m, n, k, paired(aType, bType), aBytes, bBytes)
          for (mma <- Seq(false, true)) {
            val before = driver.admissions
            val requestsBefore = driver.requests.sum
            val bytesBefore = driver.writtenBytes
            val readsBefore = driver.requests(4)
            val cycles = driver.execute(mma)
            assert(driver.admissions == before + 1, "TF32 task must enter computation")
            assert(driver.requests.sum > requestsBefore)
            assert(driver.writtenBytes - bytesBefore == m * n * 4)
            assert((driver.requests(4) > readsBefore) == mma)
            val errors = for {
              row <- 0 until m
              col <- 0 until n
              dot = (0 until k).map(kk => a(row, kk).toDouble * b(col, kk).toDouble).sum
              expected = (if (mma) 2 * dot else dot).toFloat
              actual = java.lang.Float.intBitsToFloat(driver.get(0x10000 + (row * n + col) * 4, 4).toInt)
              if actual != expected
            } yield s"($row,$col): got $actual expected $expected"
            println(s"TF32_INST array=${cM}x8 format=$name op=${if (mma) "mma" else "mm"} outcome=${if (errors.isEmpty) "numeric-pass" else "numeric-fail"} admissions=1 memory_requests=${driver.requests.sum - requestsBefore} mismatches=${errors.size} checked=${m * n} observed_cycles=$cycles")
            val mismatchCount = errors.size
            assert(mismatchCount == 0, s"$name mma=$mma: ${errors.take(4).mkString("; ")}")
          }
        }
      }
    }

    it should s"compute BF16 and FP16 MM and MMA through internal TF32 on ${cM}x8" in {
      compiled.run("internal-tf32-numeric") { dut =>
        val driver = new Driver(dut)
        val m = 2 * cM
        val n = 16
        val k = 32
        def a(row: Int, kk: Int): Float = ((row * 3 + kk * 5) % 17 - 8) / 4.0f
        def b(col: Int, kk: Int): Float = ((col * 7 + kk * 3) % 13 - 6) / 2.0f
        for ((name, dataType, aBf16, bBf16) <- Seq(
          ("BF16/BF16", 0x02, true, true),
          ("FP16/FP16", 0x03, false, false),
          ("BF16/FP16", paired(0x12, 0x11), true, false))) {
          for (row <- 0 until m; kk <- 0 until k)
            driver.put(0x1000 + (row * k + kk) * 2, encode16(a(row, kk), aBf16), 2)
          // The instruction contract stores B by output column, with K contiguous.
          for (col <- 0 until n; kk <- 0 until k)
            driver.put(0x8000 + (col * k + kk) * 2, encode16(b(col, kk), bBf16), 2)
          for (i <- 0 until m * n) driver.put(0x10000 + i * 4, BigInt("42f60000", 16), 4)
          driver.configure(m, n, k, dataType, elementBytes = 2)
          for (mma <- Seq(false, true)) {
            val before = driver.admissions
            val bytesBefore = driver.writtenBytes
            val readsBefore = driver.requests(4)
            val cycles = driver.execute(mma)
            assert(driver.admissions == before + 1)
            assert(driver.writtenBytes - bytesBefore == m * n * 4)
            assert((driver.requests(4) > readsBefore) == mma)
            for (row <- 0 until m; col <- 0 until n) {
              val dot = (0 until k).map(kk => a(row, kk).toDouble * b(col, kk).toDouble).sum
              val expected = (if (mma) 2 * dot else dot).toFloat
              val bits = driver.get(0x10000 + (row * n + col) * 4, 4)
              val actual = java.lang.Float.intBitsToFloat(bits.toInt)
              assert(actual == expected,
                s"$name mma=$mma ($row,$col): got $actual expected $expected bits=0x${bits.toString(16)}")
            }
            println(s"TF32_INST array=${cM}x8 format=$name op=${if (mma) "mma" else "mm"} M=$m N=$n K=$k outcome=numeric-pass checked=${m * n} observed_cycles=$cycles")
          }
        }
      }
    }
  }
}
