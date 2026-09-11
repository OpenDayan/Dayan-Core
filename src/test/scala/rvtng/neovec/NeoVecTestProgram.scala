package rvtng.neovec

import chisel3._
import chisel3.simulator.PeekPokeAPI._
import rvtng.top.TensorInst

import java.nio.{ByteBuffer, ByteOrder}
import java.nio.file.{Files, Path}
import scala.collection.mutable

/** Architectural instruction/byte-memory driver; no internal NeoVec signals are observed. */
private[neovec] object NeoVecTestProgram {
  val params = VecParams()
  val memoryBytes = 0x20000
  val baseA = 0x1000
  val baseB = 0x5000
  val baseC = 0x9000
  val baseE = 0xd000
  val wordMask = (BigInt(1) << 32) - 1

  final case class Instruction(word: BigInt, a: BigInt = 0, b: BigInt = 0, c: BigInt = 0)

  // Encodings are from riscv-tensor-extension-spec/Instruction/05.MACRO,
  // deliberately independent of the RTL decode constants.
  def macroInst(ext: Int, src: Int, op: Int, mode: Int = 0, group: Int = 0,
                a: BigInt = baseA, b: BigInt = baseB, c: BigInt = baseC): Instruction = {
    val rs2 = if (ext == 0 || ext == 3 && mode == 1 || ext == 1 && op == 6) 3 else 0
    Instruction((BigInt(mode) << 46) | (BigInt(op) << 40) | (BigInt(src) << 32) |
      (BigInt(ext) << 25) | (BigInt(rs2) << 20) | (BigInt(2) << 15) |
      (BigInt(group) << 12) | (BigInt(1) << 7) | 0x3f, a, b, c)
  }

  val completion = Instruction((BigInt(4) << 13) | (BigInt(1) << 12) | (BigInt(31) << 7) | 0x0b)

  final case class Shape(n: Int, d1: Int = 1, d2: Int = 1, d3: Int = 1) {
    val rows: Vector[(Int, Int, Int)] = (for {
      z <- 0 until d3; y <- 0 until d2; x <- 0 until d1
    } yield (x, y, z)).toVector
  }

  final case class Layout(strides: Vector[Int] = Vector(512, 2048, 4096), swizzle: Int = 0) {
    def address(base: Int, row: (Int, Int, Int), byte: Int = 0): Int = {
      val raw = base + row._1 * strides(0) + row._2 * strides(1) + row._3 * strides(2) + byte
      val m = (swizzle >>> 16) & 15
      val b = (swizzle >>> 8) & 15
      val s = swizzle & 15
      if (b == 0) raw else raw ^ (((raw >>> s) & (((1 << b) - 1) << m)) & 0x7fe0)
    }
  }

  def configure(shape: Shape, a: Layout = Layout(), b: Layout = Layout(),
                c: Layout = Layout(), group: Int = 0): Vector[Instruction] = {
    val values = Vector(shape.n - 1, shape.d1 - 1, shape.d2 - 1, shape.d3 - 1) ++
      a.strides ++ b.strides ++ c.strides ++ Vector(a.swizzle, b.swizzle, c.swizzle) ++
      Vector.fill(12)(0)
    values.zipWithIndex.map { case (value, address) =>
      Instruction((BigInt(4) << 23) | (BigInt(group * 32 + address) << 13) | 0x0b, c = value)
    }
  }

  def bits(f: Float): BigInt = BigInt(java.lang.Float.floatToRawIntBits(f).toLong & 0xffffffffL)
  def float(raw: BigInt): Float = java.lang.Float.intBitsToFloat(raw.toInt)
  def signed(raw: BigInt, width: Int): BigInt = {
    val value = raw & ((BigInt(1) << width) - 1)
    if (value.testBit(width - 1)) value - (BigInt(1) << width) else value
  }
  def put(memory: Array[Byte], address: Int, value: BigInt, bytes: Int): Unit =
    (0 until bytes).foreach(i => memory(address + i) = (value >> (8 * i)).toByte)
  def get(memory: Array[Byte], address: Int, bytes: Int): BigInt =
    (0 until bytes).foldLeft(BigInt(0))((v, i) => v | (BigInt(memory(address + i) & 255) << (8 * i)))

  final case class Expected(address: Int, value: BigInt, bytes: Int, tolerance: Double = 0) {
    def mismatch(memory: Array[Byte]): Option[String] = {
      val actual = get(memory, address, bytes)
      val matches = if (tolerance == 0) actual == (value & ((BigInt(1) << (8 * bytes)) - 1))
      else {
        val got = float(actual).toDouble
        val want = float(value).toDouble
        java.lang.Double.isFinite(got) && math.abs(got - want) <= tolerance * math.max(1.0, math.abs(want))
      }
      Option.unless(matches)(s"0x${address.toHexString}: got=0x${actual.toString(16)}, expected=0x${value.toString(16)}")
    }
  }

  final case class Scenario(name: String, program: Vector[Instruction], initial: Array[Byte],
                            expected: Vector[Expected], cmodelNote: String = "", seed: Int = 1,
                            rtlImplemented: Boolean = true) {
    lazy val writtenBytes: Set[Int] = expected.flatMap(e => e.address until e.address + e.bytes).toSet
    def mismatches(memory: Array[Byte]): Vector[String] = {
      val values = expected.flatMap(_.mismatch(memory))
      val guard = memory.indices.find(i => !writtenBytes(i) && memory(i) != initial(i)).map { i =>
        f"unexpected write at 0x$i%x: got=0x${memory(i) & 255}%02x, original=0x${initial(i) & 255}%02x"
      }
      values ++ guard
    }
  }

  def memory(): Array[Byte] = Array.tabulate(memoryBytes)(i => ((i * 37 + 0xa5) & 255).toByte)

  /** Export Scala-built truth for optional offline comparisons. Simulation
    * never imports expected values or calls an external executable.
    */
  def export(scenario: Scenario, directory: Path): Unit = {
    Files.createDirectories(directory)
    val program = scenario.program :+ completion
    val buffer = ByteBuffer.allocate(16 + scenario.initial.length + 32 * program.size).order(ByteOrder.LITTLE_ENDIAN)
    buffer.putLong(scenario.initial.length).putLong(program.size).put(scenario.initial)
    program.foreach(i => buffer.putLong(i.word.toLong).putLong(i.a.toLong).putLong(i.b.toLong).putLong(i.c.toLong))
    Files.write(directory.resolve("input.bin"), buffer.array())
    val expected = scenario.expected.map { e =>
      val mask = (BigInt(1) << (8 * e.bytes)) - 1
      s"${e.address}\t${e.bytes}\t${(e.value & mask).toString(16)}\t${e.tolerance}"
    }
    Files.writeString(directory.resolve("expected.tsv"), expected.mkString("\n") + "\n")
    Files.writeString(directory.resolve("cmodel-note.txt"), scenario.cmodelNote + "\n")
  }

  def run(dut: NeoVecTop, scenario: Scenario): Array[Byte] = {
    val memory = scenario.initial.clone()
    val touched = mutable.Set.empty[Int]
    final case class Response(id: BigInt, data: Vector[BigInt], due: Int)
    val pending = Vector.fill(3)(mutable.Queue.empty[Response])
    dut.io.instReq.valid.poke(false.B)
    dut.io.instReq.bits.poke(0.U.asTypeOf(new TensorInst))
    dut.io.instResp.ready.poke(false.B)
    dut.io.sbComp.ready.poke(true.B)
    dut.io.uramIfs.foreach { port =>
      port.a.ready.poke(false.B)
      port.d.valid.poke(false.B)
      if (port.d.bits.id.getWidth > 0) port.d.bits.id.poke(0.U)
      port.d.bits.data.foreach(_.foreach(_.poke(0.U)))
    }
    dut.reset.poke(true.B)
    dut.clock.step(3)
    dut.reset.poke(false.B)

    val instructions = scenario.program :+ completion
    var pc = 0
    var cycle = 0
    var completed = false
    var lastAcks = 0
    val macroCount = scenario.program.count(i => (i.word & 127) == 63)
    while (!completed && cycle < 12000) {
      val request = instructions.lift(pc)
      dut.io.instReq.valid.poke(request.nonEmpty.B)
      request.foreach { inst =>
        dut.io.instReq.bits.instWord.poke(inst.word.U)
        dut.io.instReq.bits.rs1Data.poke(inst.a.U)
        dut.io.instReq.bits.rs2Data.poke(inst.b.U)
        dut.io.instReq.bits.rdData.poke(inst.c.U)
      }
      // Independent request stalls and in-order delayed responses exercise the
      // load queues, ALU credits, store queue, and final acknowledgement lock.
      dut.io.instResp.ready.poke(((cycle % 11) >= 3).B)
      dut.io.uramIfs.zipWithIndex.foreach { case (port, index) =>
        val phase = (cycle + scenario.seed + index * 7) % 43
        port.a.ready.poke((pending(index).size < 24 && phase >= (if (index == 2) 21 else 7)).B)
        val response = pending(index).headOption.filter(_.due <= cycle)
        port.d.valid.poke(response.nonEmpty.B)
        response.foreach { r =>
          if (port.d.bits.id.getWidth > 0) port.d.bits.id.poke(r.id.U)
          port.d.bits.data.foreach(_.zip(r.data).foreach { case (data, value) => data.poke(value.U) })
        }
      }
      val issued = request.nonEmpty && dut.io.instReq.ready.peek().litToBoolean
      val received = dut.io.instResp.valid.peek().litToBoolean && dut.io.instResp.ready.peek().litToBoolean
      if (received) {
        dut.io.instResp.bits.rd.expect(31.U)
        assert(lastAcks == macroCount, s"${scenario.name}: completion before all final store acknowledgements")
        completed = true
      }
      dut.io.uramIfs.zipWithIndex.foreach { case (port, index) =>
        if (port.d.valid.peek().litToBoolean && port.d.ready.peek().litToBoolean) {
          val response = pending(index).dequeue()
          if (index == 2 && response.id == 1) lastAcks += 1
        }
        if (port.a.valid.peek().litToBoolean && port.a.ready.peek().litToBoolean) {
          val data = port.a.bits.port.map { p =>
            if (!p.valid.peek().litToBoolean) BigInt(0)
            else {
              val address = p.bits.address.peek().litValue.toInt
              val mask = p.bits.byteEnable.peek().litValue
              assert(address % 32 == 0 && address >= 0 && address + 32 <= memory.length,
                s"${scenario.name}: invalid URAM port $index address 0x${address.toHexString}")
              if (index == 2) {
                val value = p.bits.data.get.peek().litValue
                for (byte <- 0 until 32 if mask.testBit(byte)) {
                  assert(scenario.writtenBytes(address + byte),
                    s"${scenario.name}: store outside output at 0x${(address + byte).toHexString}")
                  memory(address + byte) = (value >> (byte * 8)).toByte
                  touched += address + byte
                }
                BigInt(0)
              } else get(memory, address, 32)
            }
          }.toVector
          val id = if (port.a.bits.id.getWidth == 0) BigInt(0) else port.a.bits.id.peek().litValue
          pending(index).enqueue(Response(id, data, cycle + 2 + (cycle + index * 3 + scenario.seed) % 9))
        }
      }
      dut.clock.step()
      if (issued) pc += 1
      cycle += 1
    }
    assert(completed, s"${scenario.name}: timeout at pc=$pc/${instructions.size}, lastAcks=$lastAcks/$macroCount")
    assert(pending.forall(_.isEmpty), s"${scenario.name}: completion with outstanding URAM requests")
    assert(touched.toSet == scenario.writtenBytes, s"${scenario.name}: missing output bytes")
    val errors = scenario.mismatches(memory)
    assert(errors.isEmpty, s"${scenario.name}: ${errors.take(12).mkString("; ")}")
    memory
  }
}
