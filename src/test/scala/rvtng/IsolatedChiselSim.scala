package rvtng

import chisel3.RawModule
import chisel3.simulator.{
  ChiselOptionsModifications,
  FirtoolOptionsModifications,
  HasSimulator,
  Settings
}
import chisel3.simulator.scalatest.ChiselSim
import chisel3.testing.HasTestingDirectory
import org.scalatest.{BeforeAndAfterEach, TestSuite}

private object ChiselSimRegistryLock {
  val lock = new java.util.concurrent.locks.ReentrantLock
}

private object ChiselSimResourceLimits {
  private val defaultJobs = 8

  val jobs: Int =
    sys.props
      .get("rvtng.chiselsim.jobs")
      .orElse(sys.env.get("RVTNG_CHISELSIM_JOBS"))
      .fold(defaultJobs)(_.toInt)
      .max(1)

  def common(
    modifications: _root_.svsim.CommonSettingsModifications
  ): _root_.svsim.CommonSettingsModifications = settings =>
    modifications(settings).copy(
      availableParallelism =
        _root_.svsim.CommonCompilationSettings.AvailableParallelism.UpTo(jobs)
    )

  def backend(
    modifications: _root_.svsim.BackendSettingsModifications
  ): _root_.svsim.BackendSettingsModifications = settings =>
    modifications(settings) match {
      case verilator: _root_.svsim.verilator.Backend.CompilationSettings =>
        verilator.withParallelism(
          Some(
            _root_.svsim.verilator.Backend.CompilationSettings.Parallelism
              .Uniform
              .default
              .withNum(jobs)
          )
        )
      case other => other
    }
}

/** Isolates process-global hardware registries between ChiselSim elaborations. */
trait IsolatedChiselSim extends ChiselSim with BeforeAndAfterEach { this: TestSuite =>
  private val registryLockHeld = ThreadLocal.withInitial[Boolean](() => false)

  protected final def resetElaborationState(): Unit =
    neomat.NeomatSramTestUtils.resetElaborationState()

  protected final def resetSramElaborationState(): Unit =
    resetElaborationState()

  override def simulateRaw[T <: RawModule](
    module:       => T,
    chiselOpts:   Array[String],
    firtoolOpts:  Array[String],
    settings:     Settings[T],
    subdirectory: Option[String]
  )(stimulus: T => Unit)(
    implicit hasSimulator:        HasSimulator,
    testingDirectory:             HasTestingDirectory,
    chiselOptsModifications:      ChiselOptionsModifications,
    firtoolOptsModifications:     FirtoolOptionsModifications,
    commonSettingsModifications:  _root_.svsim.CommonSettingsModifications,
    backendSettingsModifications: _root_.svsim.BackendSettingsModifications
  ): Unit = {
    resetElaborationState()
    try {
      super.simulateRaw(
        module = module,
        chiselOpts = chiselOpts,
        firtoolOpts = firtoolOpts,
        settings = settings,
        subdirectory = subdirectory
      )(stimulus)(
        hasSimulator,
        testingDirectory,
        chiselOptsModifications,
        firtoolOptsModifications,
        ChiselSimResourceLimits.common(commonSettingsModifications),
        ChiselSimResourceLimits.backend(backendSettingsModifications)
      )
    } finally {
      resetElaborationState()
    }
  }

  override protected def beforeEach(): Unit = {
    ChiselSimRegistryLock.lock.lock()
    registryLockHeld.set(true)
    try {
      resetElaborationState()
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
      try resetElaborationState()
      finally {
        if (registryLockHeld.get()) {
          registryLockHeld.remove()
          ChiselSimRegistryLock.lock.unlock()
        }
      }
    }
  }
}
