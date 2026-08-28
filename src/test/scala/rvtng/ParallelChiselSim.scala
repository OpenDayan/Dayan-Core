package svsim {

  import java.nio.file.{Files, Path, StandardOpenOption}

  /** Extra C++ flags appended to every Verilator simulation compile. */
  object RvtngSimCFlags {
    // 通过 Backend 包装器为 svsim 的 C++ 编译命令附加选项。
    // 默认启用, 置 RVTNG_CHISELSIM_CFLAGS="" 可关闭, 也可换成其它选项。
    val user: Seq[String] =
      sys.env
        .getOrElse("RVTNG_CHISELSIM_CFLAGS", "-mavx2")
        .split(' ')
        .filter(_.nonEmpty)
        .toSeq
  }

  /** Verilator Backend 装饰器: 在 compilerInvocation.arguments 末尾追加 -CFLAGS,
    * 使其同时进入实际编译命令与编译指纹 (缓存随 flags 变化正确失效)。 */
  final class RvtngVerilatorBackendWithCFlags(
    underlying:  verilator.Backend,
    extraCFlags: Seq[String]
  ) extends Backend {
    type CompilationSettings = verilator.Backend.CompilationSettings

    override def generateParameters(
      outputBinaryName:        String,
      topModuleName:           String,
      additionalHeaderPaths:   Seq[String],
      commonSettings:          CommonCompilationSettings,
      backendSpecificSettings: CompilationSettings
    ): Backend.Parameters = {
      val parameters = underlying.generateParameters(
        outputBinaryName,
        topModuleName,
        additionalHeaderPaths,
        commonSettings,
        backendSpecificSettings
      )
      if (extraCFlags.isEmpty) parameters
      else
        parameters.copy(
          compilerInvocation = parameters.compilerInvocation.copy(
            arguments = parameters.compilerInvocation.arguments ++
              Seq("-CFLAGS", extraCFlags.mkString(" "))
          )
        )
    }

    override def escapeDefine(definition: String): String = underlying.escapeDefine(definition)

    override def assertionFailed: scala.util.matching.Regex = underlying.assertionFailed
  }

  /** Test-scope access to svsim's package-private Simulation constructor. */
  object RvtngParallelSimulationBridge {
    final case class CompilationFingerprint(
      compilerPath:          String,
      compilerArguments:     Seq[String],
      compilerEnvironment:   Seq[(String, String)],
      simulationArguments:   Seq[String],
      simulationEnvironment: Seq[(String, String)]
    )

    final case class RuntimeTemplate(
      arguments:    Seq[String],
      environment:  Seq[(String, String)],
      compilerPath: String
    )

    def compilationFingerprint(backend: Backend)(
      commonSettings:           CommonCompilationSettings,
      backendSpecificSettings:  backend.CompilationSettings,
      compiledWorkingDirectory: Path
    ): CompilationFingerprint = {
      val parameters = generateParameters(backend)(
        commonSettings,
        backendSpecificSettings,
        compiledWorkingDirectory
      )
      CompilationFingerprint(
        compilerPath = parameters.compilerPath,
        compilerArguments = parameters.compilerInvocation.arguments,
        compilerEnvironment = parameters.compilerInvocation.environment,
        simulationArguments = parameters.simulationInvocation.arguments,
        simulationEnvironment = parameters.simulationInvocation.environment
      )
    }

    def runtimeTemplate(backend: Backend)(
      commonSettings:           CommonCompilationSettings,
      backendSpecificSettings:  backend.CompilationSettings,
      compiledWorkingDirectory: Path
    ): RuntimeTemplate = {
      val parameters = generateParameters(backend)(
        commonSettings,
        backendSpecificSettings,
        compiledWorkingDirectory
      )
      RuntimeTemplate(
        arguments = parameters.simulationInvocation.arguments,
        environment = parameters.simulationInvocation.environment,
        compilerPath = parameters.compilerPath
      )
    }

    private def generateParameters(backend: Backend)(
      commonSettings:           CommonCompilationSettings,
      backendSpecificSettings:  backend.CompilationSettings,
      compiledWorkingDirectory: Path
    ): Backend.Parameters =
      backend.generateParameters(
        outputBinaryName = "simulation",
        topModuleName = Workspace.testbenchModuleName,
        additionalHeaderPaths = Seq(compiledWorkingDirectory.toString),
        commonSettings = commonSettings,
        backendSpecificSettings = backendSpecificSettings
      )

    def create(
      compiledWorkingDirectory: Path,
      runWorkingDirectory:      Path,
      moduleInfo:               ModuleInfo,
      runtime:                  RuntimeTemplate,
      traceFileStem:            String
    ): Simulation = {
      Files.createDirectories(runWorkingDirectory)
      val compiledBinary = compiledWorkingDirectory.resolve("simulation").toAbsolutePath
      val runBinary = runWorkingDirectory.resolve("simulation")
      Files.deleteIfExists(runBinary)
      Files.createSymbolicLink(runBinary, compiledBinary)

      Files.writeString(
        runWorkingDirectory.resolve("compiled-from.txt"),
        compiledWorkingDirectory.toString + System.lineSeparator(),
        StandardOpenOption.CREATE,
        StandardOpenOption.TRUNCATE_EXISTING
      )

      val environment = Seq(
        "SVSIM_SIMULATION_LOG" -> runWorkingDirectory.resolve("simulation-log.txt").toString,
        "SVSIM_SIMULATION_TRACE" -> runWorkingDirectory.resolve(traceFileStem).toString
      ) ++ runtime.environment

      new Simulation(
        executableName = "simulation",
        settings = Simulation.Settings(
          customWorkingDirectory = None,
          arguments = runtime.arguments,
          environment = environment.toMap
        ),
        workingDirectoryPath = runWorkingDirectory.toString,
        moduleInfo = moduleInfo
      )
    }
  }
}

package chisel3.simulator {

  import chisel3.RawModule
  import svsim.{Backend, CommonCompilationSettings, ModuleInfo, Workspace}

  import java.io.IOException
  import java.nio.channels.FileChannel
  import java.nio.file.attribute.BasicFileAttributes
  import java.nio.file.{FileVisitResult, FileVisitor, Files, Path, Paths, StandardOpenOption}
  import java.security.MessageDigest
  import scala.collection.mutable
  import scala.jdk.CollectionConverters._
  import scala.util.{Failure, Success, Try}

  /** Compiles a Chisel design into a content-addressed cache and reuses it. */
  object RvtngCompiledSimulation {
    private val cacheFormatVersion = "rvtng-chiselsim-cache-v3"

    final class Compiled[T <: RawModule] private[RvtngCompiledSimulation] (
      val backendTag: String,
      private val runSimulation: (Path, T => Unit) => Unit
    ) {
      def run(runWorkingDirectory: Path)(stimulus: T => Unit): Unit =
        runSimulation(runWorkingDirectory, stimulus)
    }

    def compile[T <: RawModule](
      simulator:                    Simulator[_],
      module:                       () => T,
      chiselOpts:                   Array[String],
      firtoolOpts:                  Array[String],
      settings:                     Settings[T],
      cacheKey:                     String,
      cacheRoot:                    Path,
      additionalPrimarySources:     Seq[(String, String)],
      withSerializedElaboration: (() => ElaboratedModule[T]) => ElaboratedModule[T]
    )(
      implicit chiselOptsModifications:      ChiselOptionsModifications,
      firtoolOptsModifications:              FirtoolOptionsModifications,
      commonSettingsModifications:           svsim.CommonSettingsModifications,
      backendSettingsModifications:          svsim.BackendSettingsModifications
    ): Compiled[T] =
      compileForBackend(
        simulator.asInstanceOf[Simulator[Backend]],
        module,
        chiselOpts,
        firtoolOpts,
        settings,
        cacheKey,
        cacheRoot,
        additionalPrimarySources,
        withSerializedElaboration
      )

    private def compileForBackend[B <: Backend, T <: RawModule](
      simulator:                    Simulator[B],
      module:                       () => T,
      chiselOpts:                   Array[String],
      firtoolOpts:                  Array[String],
      settings:                     Settings[T],
      cacheKey:                     String,
      cacheRoot:                    Path,
      additionalPrimarySources:     Seq[(String, String)],
      withSerializedElaboration: (() => ElaboratedModule[T]) => ElaboratedModule[T]
    )(
      implicit chiselOptsModifications:      ChiselOptionsModifications,
      firtoolOptsModifications:              FirtoolOptionsModifications,
      commonSettingsModifications:           svsim.CommonSettingsModifications,
      backendSettingsModifications:          svsim.BackendSettingsModifications
    ): Compiled[T] = {
      val workspace = new Workspace(
        path = simulator.workspacePath,
        workingDirectoryPrefix = simulator.workingDirectoryPrefix
      )
      workspace.reset()
      val elaboratedModule = withSerializedElaboration { () =>
        workspace.elaborateGeneratedModule(
          generateModule = module,
          args = chiselOptsModifications(chiselOpts).toSeq,
          firtoolArgs = firtoolOptsModifications(firtoolOpts).toSeq
        )
      }

      additionalPrimarySources.foreach { case (filename, contents) =>
        val relativePath = Paths.get(filename)
        require(
          !relativePath.isAbsolute && !relativePath.iterator().asScala.exists(_.toString == ".."),
          s"Additional ChiselSim source must stay below the primary source directory: $filename"
        )
        val outputPath = Paths.get(workspace.primarySourcesPath).resolve(relativePath)
        Option(outputPath.getParent).foreach(Files.createDirectories(_))
        Files.writeString(
          outputPath,
          contents,
          StandardOpenOption.CREATE,
          StandardOpenOption.TRUNCATE_EXISTING
        )
      }

      val resolvedLibraryPaths = resolveLibraryPaths(settings.libraries)
      def compilationSettingsFor(targetWorkspace: Workspace): CommonCompilationSettings = {
        val primarySourceDirectories = findDirectories(Paths.get(targetWorkspace.primarySourcesPath))
        commonSettingsModifications(
          simulator.commonCompilationSettings.copy(
            includeDirs = Some(
              simulator.commonCompilationSettings.includeDirs.getOrElse(Seq.empty) ++
                primarySourceDirectories
            ),
            verilogPreprocessorDefines =
              simulator.commonCompilationSettings.verilogPreprocessorDefines ++
                settings.preprocessorDefines(elaboratedModule),
            fileFilter = simulator.commonCompilationSettings.fileFilter.orElse(
              settings.verilogLayers.shouldIncludeFile(elaboratedModule)
            ),
            directoryFilter = simulator.commonCompilationSettings.directoryFilter.orElse(
              settings.verilogLayers.shouldIncludeDirectory(
                elaboratedModule,
                targetWorkspace.primarySourcesPath
              )
            ),
            linkLibraryPaths =
              simulator.commonCompilationSettings.linkLibraryPaths ++
                resolvedLibraryPaths ++ settings.libraryPaths,
            simulationSettings = simulator.commonCompilationSettings.simulationSettings.copy(
              plusArgs =
                simulator.commonCompilationSettings.simulationSettings.plusArgs ++ settings.plusArgs,
              enableWavesAtTimeZero =
                simulator.commonCompilationSettings.simulationSettings.enableWavesAtTimeZero ||
                  settings.enableWavesAtTimeZero
            )
          )
        )
      }

      val localCommonSettings = compilationSettingsFor(workspace)
      workspace.generateAdditionalSources(localCommonSettings.defaultTimescale)

      val underlyingVerilator = simulator.backend match {
        case verilator: _root_.svsim.verilator.Backend => verilator
        case other =>
          throw new IllegalArgumentException(
            s"Unexpected simulation backend ${other.getClass.getName}, expected Verilator"
          )
      }
      val simulationBackend = new svsim.RvtngVerilatorBackendWithCFlags(
        underlyingVerilator,
        svsim.RvtngSimCFlags.user
      )
      val backendSettings = backendSettingsModifications(
        simulator.backendSpecificCompilationSettings
      ).asInstanceOf[_root_.svsim.verilator.Backend.CompilationSettings]
      val localCompiledWorkingDirectory =
        Paths.get(workspace.absolutePath, s"${simulator.workingDirectoryPrefix}-${simulator.tag}")
      val compilationFingerprint =
        svsim.RvtngParallelSimulationBridge.compilationFingerprint(simulationBackend)(
          commonSettings = localCommonSettings,
          backendSpecificSettings = backendSettings,
          compiledWorkingDirectory = localCompiledWorkingDirectory
        )

      val digest = cacheDigest(
        cacheKey = cacheKey,
        backendTag = simulator.tag,
        backend = underlyingVerilator,
        compilationFingerprint = compilationFingerprint,
        workspaceRoot = Paths.get(workspace.absolutePath),
        sourceRoots = Seq(
          Paths.get(workspace.primarySourcesPath),
          Paths.get(workspace.generatedSourcesPath)
        )
      )
      val cacheDirectory = cacheRoot.resolve(sanitize(cacheKey)).resolve(digest)
      val cacheLock = cacheRoot.resolve(sanitize(cacheKey)).resolve(s"$digest.lock")
      val compiledWorkingDirectory =
        cacheDirectory.resolve(s"${simulator.workingDirectoryPrefix}-${simulator.tag}")
      val completeMarker = cacheDirectory.resolve(".complete")
      val moduleInfo = ModuleInfo(
        name = elaboratedModule.wrapped.name,
        ports = elaboratedModule.ports.map(_._2)
      )

      withFileLock(cacheLock) {
        if (!Files.isRegularFile(completeMarker) ||
            !Files.isExecutable(compiledWorkingDirectory.resolve("simulation"))) {
          val cacheWorkspace = new Workspace(
            path = cacheDirectory.toString,
            workingDirectoryPrefix = simulator.workingDirectoryPrefix
          )
          cacheWorkspace.reset()
          copyTree(
            Paths.get(workspace.primarySourcesPath),
            Paths.get(cacheWorkspace.primarySourcesPath)
          )
          cacheWorkspace.elaborate(moduleInfo)
          val cacheCommonSettings = compilationSettingsFor(cacheWorkspace)
          cacheWorkspace.generateAdditionalSources(cacheCommonSettings.defaultTimescale)
          cacheWorkspace.compile(simulationBackend)(
            workingDirectoryTag = simulator.tag,
            commonSettings = cacheCommonSettings,
            backendSpecificSettings = backendSettings,
            customSimulationWorkingDirectory = None,
            verbose = simulator.verbose
          )
          Files.writeString(
            completeMarker,
            s"$cacheFormatVersion\n$digest\n",
            StandardOpenOption.CREATE,
            StandardOpenOption.TRUNCATE_EXISTING
          )
        }
      }

      val runtime = svsim.RvtngParallelSimulationBridge.runtimeTemplate(simulationBackend)(
        commonSettings = localCommonSettings,
        backendSpecificSettings = backendSettings,
        compiledWorkingDirectory = compiledWorkingDirectory
      )
      val traceEnabled = localCommonSettings.simulationSettings.enableWavesAtTimeZero
      val traceFileStem = localCommonSettings.simulationSettings.traceFileStem

      new Compiled[T](
        backendTag = simulator.tag,
        runSimulation = { (runWorkingDirectory, stimulus) =>
          val simulation = svsim.RvtngParallelSimulationBridge.create(
            compiledWorkingDirectory = compiledWorkingDirectory,
            runWorkingDirectory = runWorkingDirectory,
            moduleInfo = moduleInfo,
            runtime = runtime,
            traceFileStem = traceFileStem
          )
          val log = runWorkingDirectory.resolve("simulation-log.txt")
          val outcome = Try {
            simulation.runElaboratedModule(
              elaboratedModule = elaboratedModule,
              traceEnabled = traceEnabled
            ) { simulatedModule =>
              stimulus(simulatedModule.wrapped)
              simulatedModule.controller.completeInFlightCommands()
            }
          }.transform(
            success => postProcessLog(underlyingVerilator, log).fold[Try[Unit]](Success(success))(Failure(_)),
            original => postProcessLog(underlyingVerilator, log).fold[Try[Unit]](Failure(original))(Failure(_))
          )
          outcome.get
        }
      )
    }

    private def resolveLibraryPaths(libraries: Seq[String]): Seq[String] = {
      def parse(value: Option[String]): Map[String, String] =
        value
          .getOrElse("")
          .split(":")
          .filter(_.nonEmpty)
          .map { entry =>
            entry.split("=", 2) match {
              case Array(name, path) => name -> path
              case _ =>
                throw new IllegalArgumentException(
                  s"Invalid link library mapping `$entry`; expected `<name>=<path>`"
                )
            }
          }
          .toMap

      val available = parse(sys.props.get("chiselsim.libraries")) ++
        parse(sys.env.get("CHISELSIM_LIBS"))
      libraries.map { name =>
        available.getOrElse(
          name,
          throw new NoSuchElementException(
            s"Link library `$name` not found in CHISELSIM_LIBS/chiselsim.libraries"
          )
        )
      }
    }

    private def findDirectories(root: Path): Seq[String] = {
      val directories = mutable.LinkedHashSet.empty[String]
      Files.walkFileTree(root, new FileVisitor[Path] {
        override def preVisitDirectory(dir: Path, attrs: BasicFileAttributes) =
          FileVisitResult.CONTINUE
        override def visitFile(file: Path, attrs: BasicFileAttributes) =
          FileVisitResult.CONTINUE
        override def visitFileFailed(file: Path, error: IOException) = throw error
        override def postVisitDirectory(dir: Path, error: IOException) = {
          if (error != null) throw error
          directories += dir.toString
          FileVisitResult.CONTINUE
        }
      })
      directories.toSeq.sorted
    }

    private def cacheDigest(
      cacheKey:               String,
      backendTag:             String,
      backend:                Backend,
      compilationFingerprint: svsim.RvtngParallelSimulationBridge.CompilationFingerprint,
      workspaceRoot:          Path,
      sourceRoots:            Seq[Path]
    ): String = {
      val digest = MessageDigest.getInstance("SHA-256")
      def update(value: String): Unit =
        digest.update((value.length.toString + ":" + value + "\n").getBytes("UTF-8"))
      val workspacePath = workspaceRoot.toAbsolutePath.normalize().toString
      val parallelismArgument = "(?<!\\S)-j\\s+\\d+(?!\\S)".r
      def normalize(value: String): String =
        parallelismArgument.replaceAllIn(
          value.replace(workspacePath, "$WORKSPACE"),
          _ => java.util.regex.Matcher.quoteReplacement("-j $PARALLELISM"))
      def normalizeCompilerArguments(values: Seq[String]): Seq[String] = {
        val normalized = mutable.ArrayBuffer.empty[String]
        var index = 0
        while (index < values.length) {
          normalized += normalize(values(index))
          if (values(index) == "-j" && index + 1 < values.length) {
            normalized += "$PARALLELISM"
            index += 2
          } else {
            index += 1
          }
        }
        normalized.toSeq
      }
      def updateSeq(label: String, values: Seq[String]): Unit = {
        update(label)
        values.foreach(value => update(normalize(value)))
      }
      def updateEnvironment(label: String, values: Seq[(String, String)]): Unit =
        updateSeq(label, values.map { case (name, value) => s"$name=${normalize(value)}" })

      update(cacheFormatVersion)
      update(cacheKey)
      update(backendTag)
      update(backend.getClass.getName)
      update(normalize(compilationFingerprint.compilerPath))
      // Build parallelism only changes how fast Verilator compiles. Keeping it
      // out of the content key lets suites with different simulation job caps
      // share the same executable.
      updateSeq("compiler-arguments",
        normalizeCompilerArguments(compilationFingerprint.compilerArguments))
      updateEnvironment("compiler-environment", compilationFingerprint.compilerEnvironment)
      updateSeq("simulation-arguments", compilationFingerprint.simulationArguments)
      updateEnvironment("simulation-environment", compilationFingerprint.simulationEnvironment)

      sourceRoots.zipWithIndex.foreach { case (root, rootIndex) =>
        val stream = Files.walk(root)
        try {
          stream.iterator().asScala
            .filter(Files.isRegularFile(_))
            .toSeq
            .sortBy(path => root.relativize(path).toString)
            .foreach { path =>
              update(s"$rootIndex:${root.relativize(path)}")
              val input = Files.newInputStream(path)
              try {
                val buffer = new Array[Byte](64 * 1024)
                var read = input.read(buffer)
                while (read >= 0) {
                  if (read > 0) digest.update(buffer, 0, read)
                  read = input.read(buffer)
                }
              } finally input.close()
            }
        } finally stream.close()
      }
      digest.digest().map(byte => f"${byte & 0xff}%02x").mkString
    }

    private def copyTree(source: Path, destination: Path): Unit = {
      val stream = Files.walk(source)
      try {
        stream.iterator().asScala.foreach { path =>
          val target = destination.resolve(source.relativize(path).toString)
          if (Files.isDirectory(path)) Files.createDirectories(target)
          else {
            Files.createDirectories(target.getParent)
            Files.copy(path, target)
          }
        }
      } finally stream.close()
    }

    private def withFileLock[T](lockPath: Path)(body: => T): T = {
      Files.createDirectories(lockPath.getParent)
      val channel = FileChannel.open(
        lockPath,
        StandardOpenOption.CREATE,
        StandardOpenOption.WRITE
      )
      val lock = channel.lock()
      try body
      finally {
        lock.release()
        channel.close()
      }
    }

    private def postProcessLog(backend: Backend, log: Path): Option[Throwable] = {
      if (!Files.isRegularFile(log)) return None
      val source = scala.io.Source.fromFile(log.toFile)
      val lines = try {
        source.getLines().zipWithIndex.collect {
          case (line, lineNo) if backend.assertionFailed.matches(line) => line -> lineNo
        }.toSeq
      } finally source.close()

      Option.when(lines.nonEmpty)(
        new Exceptions.AssertionFailed(
          simulatorOutput = lines.map(_._1).mkString("\n"),
          message =
            s"""|The following assertion failures were extracted from the log file:
                |
                |  lineNo  line
                |  ${"-" * 76}
                |${lines.map { case (line, lineNo) => f"$lineNo%8d  $line" }.mkString("\n")}
                |
                |For more information, see the complete log file:
                |
                |  $log""".stripMargin
        )
      )
    }

    private def sanitize(value: String): String =
      value.replaceAll("[^-_.A-Za-z0-9]", "-")
  }
}

package rvtng {

  import chisel3.{Module, RawModule}
  import chisel3.simulator.stimulus.ResetProcedure
  import chisel3.simulator.{
    ChiselOptionsModifications,
    FirtoolOptionsModifications,
    HasSimulator,
    Settings
  }
  import chisel3.simulator.scalatest.{ChiselSim, HasCliOptions}
  import chisel3.testing.HasTestingDirectory
  import org.scalatest.TestSuite
  import svsim.Backend.HarnessCompilationFlags.enableFstTracingSupport
  import svsim.CommonCompilationSettings.VerilogPreprocessorDefine
  import svsim.Workspace

  import java.nio.file.Path
  import java.util.concurrent.atomic.AtomicLong
  import java.util.concurrent.locks.ReentrantLock
  import java.util.concurrent.Executors
  import scala.concurrent.duration.Duration
  import scala.concurrent.{Await, ExecutionContext, Future}
  import scala.util.{Failure, Try}

  final case class ChiselSimTraceScope(pattern: String, levels: Int = 0) {
    require(pattern.nonEmpty, "ChiselSim trace scope pattern must not be empty")
    require(
      !pattern.exists(ch => ch == '\n' || ch == '\r' || ch == '"'),
      s"ChiselSim trace scope pattern contains an unsupported character: $pattern"
    )
    require(levels >= 0, s"ChiselSim trace scope levels must be non-negative, got $levels")
  }

  final case class ChiselSimTraceConfig(
    depth:          Option[Int] = None,
    excludedScopes: Seq[ChiselSimTraceScope] = Seq.empty
  ) {
    depth.foreach(value => require(value > 0, s"ChiselSim trace depth must be positive, got $value"))

    private[rvtng] def additionalPrimarySources: Seq[(String, String)] =
      if (excludedScopes.isEmpty) Seq.empty
      else {
        val directives = excludedScopes.distinct.map { scope =>
          s"tracing_off -scope \"${scope.pattern}\" -levels ${scope.levels}"
        }
        Seq(
          "rvtng-trace-filter.vlt" ->
            ("`verilator_config\n" + directives.mkString("\n") + "\n")
        )
      }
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

  private object ChiselSimCompileSettings {
    private def positiveIntEnv(name: String): Option[Int] =
      sys.env.get(name).map { value =>
        scala.util.Try(value.toInt).toOption.filter(_ > 0).getOrElse {
          throw new IllegalArgumentException(
            s"$name must be a positive integer, got '$value'"
          )
        }
      }

    val traceDepth: Option[Int] = positiveIntEnv("RVTNG_CHISELSIM_TRACE_DEPTH")

    def backend(
      modifications: _root_.svsim.BackendSettingsModifications,
      depth:        Option[Int]
    ): _root_.svsim.BackendSettingsModifications = settings =>
      modifications(settings) match {
        case verilator: _root_.svsim.verilator.Backend.CompilationSettings =>
          depth.fold(verilator) { value =>
            verilator.traceStyle.fold(verilator) { traceStyle =>
              verilator.withTraceStyle(Some(traceStyle.copy(traceDepth = Some(value))))
            }
          }
        case other => other
      }
  }

  private[rvtng] object ParallelChiselSimRuntime {
    private val elaborationLock = new ReentrantLock(true)
    private val runId = new AtomicLong(0L)
    private val processId = ProcessHandle.current().pid()

    def withSerializedElaboration[T](body: => T): T = {
      elaborationLock.lock()
      try {
        resetElaborationStateUnsafe()
        body
      } finally {
        try resetElaborationStateUnsafe()
        finally elaborationLock.unlock()
      }
    }

    def resetElaborationState(): Unit =
      withSerializedElaboration(())

    def nextRunName(label: String): String =
      s"${sanitize(label)}-run-$processId-${runId.incrementAndGet()}"

    def workingDirectory(
      testingDirectory: HasTestingDirectory,
      subdirectory:     Option[String],
      label:            String,
      backendTag:       String
    ): Path = {
      val parent = subdirectory.fold(testingDirectory)(testingDirectory.withSubdirectory)
      parent.getDirectory
        .resolve("runs")
        .resolve(nextRunName(label))
        .resolve(s"workdir-$backendTag")
    }

    private def resetElaborationStateUnsafe(): Unit =
      neomat.NeomatSramTestUtils.resetElaborationState()

    private def sanitize(value: String): String =
      value.replaceAll("[^-_.A-Za-z0-9]", "-")
  }

  final class CachedChiselSimulation[T <: Module] private[rvtng] (
    compiled: _root_.chisel3.simulator.RvtngCompiledSimulation.Compiled[T]
  ) {
    def run(
      name:                   String,
      additionalResetCycles: Int = 0
    )(stimulus: T => Unit)(implicit testingDirectory: HasTestingDirectory): Unit = {
      val runWorkingDirectory = workingDirectory(testingDirectory, name)
      compiled.run(runWorkingDirectory) { dut =>
        ResetProcedure.module(additionalResetCycles)(dut)
        stimulus(dut)
      }
    }

    def runParallel(
      scenarios: (String, T => Unit)*
    )(implicit testingDirectory: HasTestingDirectory): Unit = {
      require(scenarios.nonEmpty, "runParallel requires at least one scenario")
      val threadCount = math.min(scenarios.size, ChiselSimResourceLimits.jobs)
      val executor = Executors.newFixedThreadPool(threadCount)
      implicit val executionContext = ExecutionContext.fromExecutorService(executor)
      try {
        val outcomes = scenarios.map { case (name, stimulus) =>
          Future(Try(run(name)(stimulus)))
        }
        Await.result(Future.sequence(outcomes), Duration.Inf).collectFirst {
          case Failure(error) => throw error
        }
      } finally {
        executionContext.shutdown()
      }
    }

    private def workingDirectory(
      testingDirectory: HasTestingDirectory,
      name:             String
    ): Path = ParallelChiselSimRuntime.workingDirectory(
      testingDirectory = testingDirectory,
      subdirectory = None,
      label = name,
      backendTag = compiled.backendTag
    )
  }

  /**
    * ChiselSim adapter for safe parallel elaboration and cached simulation.
    *
    * All `simulate` calls serialize XS-Utils elaboration state, reuse a
    * content-addressed simulator binary under build/chiselsim-cache, and leave
    * cache-miss compilation plus simulation parallel. `compileCached` exposes
    * the same compiled binary for several explicitly parallel scenarios. Every
    * run gets an independent svsim process, execution script, log, and trace
    * directory.
    */
  trait ParallelChiselSim extends ChiselSim { this: TestSuite =>
    addOption(
      HasCliOptions.CliOption.flag(
        name = "emitFst",
        help = "compile with FST waveform support and start dumping waves at time zero",
        updateCommonSettings = commonSettings => {
          require(
            getOption[Unit]("emitVcd").isEmpty,
            "emitFst and emitVcd cannot be enabled together"
          )
          commonSettings.copy(
            verilogPreprocessorDefines =
              commonSettings.verilogPreprocessorDefines :+
                VerilogPreprocessorDefine(enableFstTracingSupport),
            simulationSettings = commonSettings.simulationSettings.copy(
              enableWavesAtTimeZero = true
            )
          )
        },
        updateBackendSettings = {
          case verilator: _root_.svsim.verilator.Backend.CompilationSettings =>
            import _root_.svsim.verilator.Backend.CompilationSettings.{
              TraceKind,
              TraceStyle
            }

            val traceStyle = verilator.traceStyle
              .map(_.copy(kind = TraceKind.Fst()))
              .getOrElse(TraceStyle(kind = TraceKind.Fst()))
            val withTraceDepth = ChiselSimCompileSettings.traceDepth
              .fold(traceStyle)(depth => traceStyle.copy(traceDepth = Some(depth)))
            verilator.withTraceStyle(Some(withTraceDepth))
          case other =>
            throw new IllegalArgumentException(
              s"FST waveform output is only supported by Verilator, not ${other.getClass.getName}"
            )
        }
      )
    )

    protected final def resetElaborationState(): Unit =
      ParallelChiselSimRuntime.resetElaborationState()

    protected final def resetSramElaborationState(): Unit =
      resetElaborationState()

    protected final def compileCached[T <: Module](
      cacheKey:    String,
      module:      => T,
      chiselOpts:  Array[String] = Array.empty,
      firtoolOpts: Array[String] = Array.empty,
      settings:    Settings[T] = Settings.default[T],
      traceConfig: ChiselSimTraceConfig = ChiselSimTraceConfig()
    )(
      implicit hasSimulator:        HasSimulator,
      testingDirectory:             HasTestingDirectory,
      chiselOptsModifications:      ChiselOptionsModifications,
      firtoolOptsModifications:     FirtoolOptionsModifications,
      commonSettingsModifications:  _root_.svsim.CommonSettingsModifications,
      backendSettingsModifications: _root_.svsim.BackendSettingsModifications
    ): CachedChiselSimulation[T] = {
      val compileDirectory = testingDirectory.withSubdirectory(
        s"compile/${ParallelChiselSimRuntime.nextRunName(cacheKey)}"
      )
      val simulator = hasSimulator.getSimulator(compileDirectory)
      val compiled = _root_.chisel3.simulator.RvtngCompiledSimulation.compile(
        simulator = simulator,
        module = () => module,
        chiselOpts = chiselOpts,
        firtoolOpts = firtoolOpts,
        settings = settings,
        cacheKey = cacheKey,
        cacheRoot = Workspace.getProjectRootOrCwd.resolve("build/chiselsim-cache"),
        additionalPrimarySources = traceConfig.additionalPrimarySources,
        withSerializedElaboration =
          (generate: () => _root_.chisel3.simulator.ElaboratedModule[T]) =>
          ParallelChiselSimRuntime.withSerializedElaboration(generate())
      )(
        chiselOptsModifications,
        firtoolOptsModifications,
        ChiselSimResourceLimits.common(commonSettingsModifications),
        ChiselSimResourceLimits.backend(
          ChiselSimCompileSettings.backend(
            backendSettingsModifications,
            traceConfig.depth.orElse(ChiselSimCompileSettings.traceDepth)
          )
        )
      )
      new CachedChiselSimulation(compiled)
    }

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
      val compileDirectory = testingDirectory.withSubdirectory(
        s"compile/${ParallelChiselSimRuntime.nextRunName("auto")}"
      )
      val simulator = hasSimulator.getSimulator(compileDirectory)
      val compiled = _root_.chisel3.simulator.RvtngCompiledSimulation.compile(
        simulator = simulator,
        module = () => module,
        chiselOpts = chiselOpts,
        firtoolOpts = firtoolOpts,
        settings = settings,
        cacheKey = "auto",
        cacheRoot = Workspace.getProjectRootOrCwd.resolve("build/chiselsim-cache"),
        additionalPrimarySources = Seq.empty,
        withSerializedElaboration =
          (generate: () => _root_.chisel3.simulator.ElaboratedModule[T]) =>
          ParallelChiselSimRuntime.withSerializedElaboration(generate())
      )(
        chiselOptsModifications,
        firtoolOptsModifications,
        ChiselSimResourceLimits.common(commonSettingsModifications),
        ChiselSimResourceLimits.backend(backendSettingsModifications)
      )
      val runWorkingDirectory = ParallelChiselSimRuntime.workingDirectory(
        testingDirectory = testingDirectory,
        subdirectory = subdirectory,
        label = "simulation",
        backendTag = compiled.backendTag
      )
      try {
        compiled.run(runWorkingDirectory)(stimulus)
      } finally {
        ParallelChiselSimRuntime.resetElaborationState()
      }
    }
  }
}
