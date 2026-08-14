package rvtng

import chisel3.simulator.scalatest.ChiselSim
import org.scalatest.{BeforeAndAfterEach, TestSuite}

private object ChiselSimRegistryLock {
  val lock = new java.util.concurrent.locks.ReentrantLock
}

/** Isolates XS-Utils' process-global SRAM/MBIST registries between ChiselSim elaborations. */
trait IsolatedChiselSim extends ChiselSim with BeforeAndAfterEach { this: TestSuite =>
  private val registryLockHeld = ThreadLocal.withInitial[Boolean](() => false)

  protected final def resetSramElaborationState(): Unit =
    neomat.NeomatSramTestUtils.resetSramProtoDefinitions()

  override protected def beforeEach(): Unit = {
    ChiselSimRegistryLock.lock.lock()
    registryLockHeld.set(true)
    try {
      resetSramElaborationState()
      utils.RVTIntPlacer.clear()
      super.beforeEach()
    } catch {
      case error: Throwable =>
        registryLockHeld.remove()
        ChiselSimRegistryLock.lock.unlock()
        throw error
    }
  }

  override protected def afterEach(): Unit = {
    try super.afterEach()
    finally {
      utils.RVTIntPlacer.clear()
      if (registryLockHeld.get()) {
        registryLockHeld.remove()
        ChiselSimRegistryLock.lock.unlock()
      }
    }
  }
}
