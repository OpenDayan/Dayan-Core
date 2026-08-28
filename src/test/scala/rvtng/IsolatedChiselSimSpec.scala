package rvtng

import chisel3._
import org.scalatest.flatspec.AnyFlatSpec
import rvtng.utils.SramQueueV3

import java.util.concurrent.{CountDownLatch, Executors, TimeUnit}
import scala.collection.mutable
import scala.concurrent.duration._
import scala.concurrent.{Await, ExecutionContext, Future}

class IsolatedChiselSimSpec extends AnyFlatSpec with IsolatedChiselSim {
  behavior of "ParallelChiselSim"

  private def field(owner: AnyRef, suffix: String) = {
    val result = owner.getClass.getDeclaredFields
      .find(_.getName.endsWith(suffix))
      .getOrElse(throw new NoSuchFieldException(s"${owner.getClass.getName} $suffix"))
    result.setAccessible(true)
    result
  }

  private def mbistNodeCount: Int =
    field(xs.utils.mbist.Mbist, "globalNodes")
      .get(xs.utils.mbist.Mbist)
      .asInstanceOf[Seq[_]]
      .size

  private def sramDefinitionCount: Int =
    field(xs.utils.sram.SramProto, "defMap")
      .get(xs.utils.sram.SramProto)
      .asInstanceOf[mutable.Map[_, _]]
      .size

  it should "release module-holding registries after every simulation" in {
    for (_ <- 0 until 2) {
      simulate(new SramQueueV3(UInt(8.W), entries = 4, hasMbist = true, suffix = "_isolation")) { dut =>
        assert(mbistNodeCount == 0)
        assert(sramDefinitionCount == 0)
        xs.utils.FileRegisters.add("isolation-probe.txt", dut.toString)
        assert(xs.utils.FileRegisters.files.nonEmpty)
      }

      assert(mbistNodeCount == 0)
      assert(sramDefinitionCount == 0)
      assert(xs.utils.FileRegisters.files.isEmpty)
    }
  }

  it should "serialize elaboration without serializing simulation" in {
    val simulationsStarted = new CountDownLatch(2)
    implicit val executionContext =
      ExecutionContext.fromExecutorService(Executors.newFixedThreadPool(2))

    try {
      val simulations = (0 until 2).map { index =>
        Future {
          simulate(
            new SramQueueV3(
              UInt(8.W),
              entries = 4,
              hasMbist = true,
              suffix = s"_parallel_$index"
            )
          ) { dut =>
            simulationsStarted.countDown()
            assert(
              simulationsStarted.await(60, TimeUnit.SECONDS),
              "the second simulation did not start while the first was running"
            )
            dut.clock.step()
          }
        }
      }

      Await.result(Future.sequence(simulations), 2.minutes)
    } finally {
      executionContext.shutdown()
    }
  }

  it should "compile once and run independent cached simulations in parallel" in {
    val compiled = compileCached(
      cacheKey = "parallel-chiselsim-sram-queue",
      module = new SramQueueV3(
        UInt(8.W),
        entries = 4,
        hasMbist = true,
        suffix = "_compiled"
      )
    )

    compiled.runParallel(
      "producer" -> { dut =>
        dut.io.enq.valid.poke(false.B)
        dut.io.deq.ready.poke(false.B)
        dut.clock.step(2)
      },
      "consumer" -> { dut =>
        dut.io.enq.valid.poke(false.B)
        dut.io.deq.ready.poke(true.B)
        dut.clock.step(2)
      }
    )
  }
}
