package rvtng.network

  import chisel3._
  import chisel3.simulator.scalatest.ChiselSim
  import org.scalatest.flatspec.AnyFlatSpec
  import rvtng.vec.VecParams

  import scala.collection.mutable
  import scala.util.Random

  class ShuffleSpec extends AnyFlatSpec with rvtng.IsolatedChiselSim {
    behavior of "Shuffle"

    private def expected(opcode: Int, amount: Int, input: Vector[BigInt]): Vector[BigInt] = {
      val n = input.length
      val a = amount & (n - 1)

      opcode match {
        case 0 | 1 => Vector.tabulate(n)(i => input(i ^ a))
        case 2 | 3 => Vector.tabulate(n)(i => input((i + a) & (n - 1)))
        case 4 | 5 => Vector.fill(n)(input(a))
        case _     => Vector.tabulate(n)(i => input(i))
      }
    }

    it should "match xor ror and broadcast semantics" in {
      val n = 64
      val rng = new Random(0)
      val params = VecParams(laneWidth = n)
      val pending = mutable.Queue.empty[Vector[BigInt]]

      simulate(new Shuffle(UInt(32.W), params)) { dut =>
        dut.io.inValid.poke(false.B)
        dut.clock.step(4)

        def checkOutput(): Unit = {
          if (dut.io.outValid.peek().litToBoolean) {
            val exp = pending.dequeue()
            for (i <- 0 until n) {
              dut.io.out(i).expect(exp(i).U)
            }
          }
        }

        for (_ <- 0 until 200) {
          val opcode = rng.nextInt(6)
          val amount = rng.nextInt(n)
          val input = Vector.fill(n)(BigInt(32, rng))

          dut.io.inValid.poke(true.B)
          dut.io.opcode.poke(opcode.U)
          dut.io.amount.poke(amount.U)
          for (i <- 0 until n) {
            dut.io.rs(i).poke(input(i).U)
          }

          pending.enqueue(expected(opcode, amount, input))
          dut.clock.step()
          checkOutput()
        }

        dut.io.inValid.poke(false.B)
        while (pending.nonEmpty) {
          dut.clock.step()
          checkOutput()
        }

        dut.clock.step()
        dut.io.outValid.expect(false.B)
      }
    }

    it should "compress group-zero lanes and repeat the packed result" in {
      val n = 64
      val params = VecParams(laneWidth = n)

      simulate(new Shuffle(UInt(32.W), params)) { dut =>
        dut.io.inValid.poke(false.B)
        dut.clock.step(4)

        for (lane <- 0 until n) {
          dut.io.rs(lane).poke((0x1000 + lane).U)
        }

        for (opcode <- Seq(6, 7); amount <- 0 to 4) {
          dut.io.inValid.poke(true.B)
          dut.io.opcode.poke(opcode.U)
          dut.io.amount.poke(amount.U)
          dut.clock.step()
          dut.io.inValid.poke(false.B)

          while (!dut.io.outValid.peek().litToBoolean) {
            dut.clock.step()
          }

          val groupSize = 1 << (amount + 1)
          val packedLaneCount = n / groupSize
          for (lane <- 0 until n) {
            val packedLane = lane % packedLaneCount
            dut.io.out(lane).expect((0x1000 + packedLane * groupSize).U)
          }
        }
      }
    }

    it should "decompress and broadcast each packed lane across its group" in {
      val n = 64
      val params = VecParams(laneWidth = n)

      simulate(new Shuffle(UInt(32.W), params)) { dut =>
        dut.io.inValid.poke(false.B)
        dut.clock.step(4)

        for (opcode <- Seq(6, 7); amount <- 0 to 4) {
          for (lane <- 0 until n) {
            dut.io.rs(lane).poke((0x2000 + lane).U)
          }
          dut.io.inValid.poke(true.B)
          dut.io.opcode.poke(opcode.U)
          dut.io.amount.poke((n / 2 + amount).U)
          dut.clock.step()
          dut.io.inValid.poke(false.B)

          while (!dut.io.outValid.peek().litToBoolean) {
            dut.clock.step()
          }

          val groupSize = 1 << (amount + 1)
          for (lane <- 0 until n) {
            dut.io.out(lane).expect((0x2000 + lane / groupSize).U)
          }
        }
      }
    }

    it should "scatter packed sub-byte words at four-eighths through seven-eighths ratios" in {
      val n = 64
      val amountWidth = 6
      val params = VecParams(laneWidth = n)
      val ratioAmounts = Seq(
        4 -> (n / 2),
        5 -> (n / 2 + amountWidth - 1),
        6 -> (n / 2 + amountWidth),
        7 -> (n / 2 + amountWidth + 1)
      )

      simulate(new Shuffle(UInt(32.W), params)) { dut =>
        dut.io.inValid.poke(false.B)
        dut.clock.step(4)

        for (lane <- 0 until n) {
          dut.io.rs(lane).poke((0x3000 + lane).U)
        }

        for (opcode <- Seq(6, 7); (numerator, amount) <- ratioAmounts) {
          dut.io.inValid.poke(true.B)
          dut.io.opcode.poke(opcode.U)
          dut.io.amount.poke(amount.U)
          dut.clock.step()
          dut.io.inValid.poke(false.B)

          while (!dut.io.outValid.peek().litToBoolean) {
            dut.clock.step()
          }

          for (lane <- 0 until n) {
            dut.io.out(lane).expect((0x3000 + numerator * lane / 8).U)
          }
        }
      }
    }
  }
