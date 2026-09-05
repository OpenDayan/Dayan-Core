package build

import os.write.over
// import Mill dependency
import mill._
import mill.scalalib._
import mill.scalalib.publish._
import scalafmt._
import mill.util._
import mill.api.BuildCtx
import coursier.maven.MavenRepository

object v {
  val chisel6 = "6.7.0"
  val chisel7 = "7.9.0"
  val chiselDefault = chisel7
  val scalaVersions = Map(
    chisel6 -> "2.13.16",
    chisel7 -> "2.13.18"
  )
  val chiselCrossVersions = Map(
    chisel6 -> (
      mvn"org.chipsalliance::chisel:$chisel6",
      mvn"org.chipsalliance:::chisel-plugin:$chisel6",
      mvn"edu.berkeley.cs::chiseltest:6.0.0"
    ),
    chisel7 -> (
      mvn"org.chipsalliance::chisel:$chisel7",
      mvn"org.chipsalliance:::chisel-plugin:$chisel7",
      mvn"edu.berkeley.cs::chiseltest:7.0.0"
    )
  )
  val mainargs = mvn"com.lihaoyi::mainargs:0.5.0"
  val json4sJackson = mvn"org.json4s::json4s-jackson:4.0.5"
  def scalaReflectVersions = (v: String) =>
    mvn"org.scala-lang:scala-reflect:${scalaVersions(v)}"
  val sourcecode = mvn"com.lihaoyi::sourcecode:0.4.4"
  val scalatest = mvn"org.scalatest::scalatest:3.2.19"
}

val packageName = "rvtng"
val rocketchipPath = BuildCtx.workspaceRoot / "dependencies" / "rocket-chip"

object `package` extends SbtModule with ScalafmtModule {
  def chiselVersion = v.chiselDefault
  def scalaVersion = v.scalaVersions(chiselVersion)
  def chiselMvn = v.chiselCrossVersions(chiselVersion)._1
  def chiselPluginMvn = v.chiselCrossVersions(chiselVersion)._2

  trait CommonModule extends ScalaModule {
    def scalaVersion = v.scalaVersions(chiselVersion)
    def chiselModule = None
    def chiselPluginJar = Task(None)
    def chiselMvn = Some(v.chiselCrossVersions(chiselVersion)._1)
    def chiselPluginMvn = Some(v.chiselCrossVersions(chiselVersion)._2)
    def mvnDeps = Task(super.mvnDeps() ++ chiselMvn)
    def scalacPluginMvnDeps = Task(
      super.scalacPluginMvnDeps() ++ chiselPluginMvn.toSeq
    )
  }

  object dependencies extends CommonModule {
    object macros extends CommonModule {
      def scalaReflectMvn = v.scalaReflectVersions(chiselVersion)
    }

    object `rocket-chip` extends CommonModule {
      override def resources = Task.Sources {
        rocketchipPath / "src" / "main" / "resources"
      }
      override def mvnDeps = super.mvnDeps() ++ Seq(
        v.json4sJackson,
        v.mainargs
      )

      object dependencies extends CommonModule {
        object hardfloat extends CommonModule {
          object hardfloat extends CommonModule
        }
        object cde extends CommonModule {
          object cde extends CommonModule
        }
        object diplomacy extends CommonModule {
          object diplomacy extends CommonModule {
            override def moduleDeps = super.moduleDeps ++ Seq(cde.cde)
            override def mvnDeps = super.mvnDeps() ++ Seq(v.sourcecode)
          }
        }
      }

      override def moduleDeps = super.moduleDeps ++ Seq(
        macros,
        dependencies.hardfloat.hardfloat,
        dependencies.cde.cde,
        dependencies.diplomacy.diplomacy
      )
    }

    object `xs-utils` extends CommonModule {
      override def moduleDeps =
        super.moduleDeps ++ Seq(`rocket-chip`)
      override def scalacOptions =
        super.scalacOptions() ++ Seq("-Ymacro-annotations", "-Ytasty-reader")
      override def allSourceFiles = Task {
        super
          .allSourceFiles()
          .filter { pr => pr.path.toString.contains("src/main/scala") }
          .filterNot { pr =>
            pr.path.toString.contains(
              "src/main/scala/xs/utils/debug/HardwareAssertion.scala"
            ) ||
            pr.path.toString.contains(
              "src/main/scala/xs/utils/cache"
            )
          }
      }
    }

    object yunsuan extends CommonModule {
      override def scalacOptions =
        super.scalacOptions() ++ Seq("-language:reflectiveCalls")
      override def allSourceFiles = Task {
        super
          .allSourceFiles()
          .filter(_.path.toString.contains("src/main/scala"))
      }
    }
  }

  override def forkArgs = super.forkArgs() ++ Seq("-Xmx128G", "-Xss192m")

  override def moduleDeps =
    super.moduleDeps ++ Seq(
      dependencies.`rocket-chip`,
      dependencies.`xs-utils`,
      dependencies.yunsuan,
    )
  def mvnDeps = Seq(chiselMvn)
  def scalacPluginMvnDeps = Seq(chiselPluginMvn)
  override def scalacOptions =
    super.scalacOptions() ++ Seq("-Ymacro-annotations")

  def transitiveSourceFiles = Task {
    Task.traverse(recursiveModuleDeps.toSeq)(_.allSourceFiles)().flatten
  }

  def genTop = Task.Input { sys.props.getOrElse("top", "") }
  def genModulePrefix = Task.Input { sys.props.getOrElse("module-prefix", "") }
  def genReplSeqMem = Task.Input { sys.props.getOrElse("repl-seq-mem", "") }
  def genEnableMat = Task.Input { sys.props.getOrElse("rvtng.enableMat", "true") }
  def genEnableLSU = Task.Input { sys.props.getOrElse("rvtng.enableLSU", "true") }
  def genEnableVec = Task.Input { sys.props.getOrElse("rvtng.enableVec", "true") }
  def genEnableMacro = Task.Input { sys.props.getOrElse("rvtng.enableMacro", "true") }
  def genResourceIssueEntries = Task.Input { sys.props.getOrElse("rvtng.resourceIssueEntries", "16") }
  def genResourceWaitEntries = Task.Input { sys.props.getOrElse("rvtng.resourceWaitEntries", "64") }
  def gen = Task {
    val top = genTop()
    val modulePrefix = genModulePrefix()
    val replSeqMem = genReplSeqMem()
    val enableMat = genEnableMat()
    val enableLSU = genEnableLSU()
    val enableVec = genEnableVec()
    val enableMacro = genEnableMacro()
    val resourceIssueEntries = genResourceIssueEntries()
    val resourceWaitEntries = genResourceWaitEntries()
    if (top == "") {
      Task.log.error(
        "Please provide top name via -D top=[TOP Name]"
      )
      sys.exit(1)
    }
    // cache, auto-detect changes in source files
    val _ = transitiveSourceFiles()
    Task.log.info(s"Current top: ${top}")
    Task.log.info(s"Generating Verilog...")
    val argMap =
      Map(
        "--top" -> top,
        "--module-prefix" -> modulePrefix,
        "--repl-seq-mem" -> replSeqMem
      )
    BuildCtx.withFilesystemCheckerDisabled {
      Jvm.callProcess(
        mainClass = s"${packageName}.Main",
        classPath = runClasspath().map(_.path),
        jvmArgs = Seq(
          s"-Drvtng.enableMat=${enableMat}",
          s"-Drvtng.enableLSU=${enableLSU}",
          s"-Drvtng.enableVec=${enableVec}",
          s"-Drvtng.enableMacro=${enableMacro}",
          s"-Drvtng.resourceIssueEntries=${resourceIssueEntries}",
          s"-Drvtng.resourceWaitEntries=${resourceWaitEntries}"
        ),
        mainArgs = argMap
          .filter(kv => kv._2.nonEmpty)
          .toSeq
          .flatMap(kv => Seq(kv._1, kv._2)),
        env = Map(
          "PATH" -> s"${sys.env.getOrElse("PATH", "")}"
        ),
        cwd = BuildCtx.workspaceRoot,
        stdout = os.Inherit,
        stderr = os.Inherit
      )
    }
  }

  object test extends SbtTests with TestModule.ScalaTest {
    private val flexVecIntegrationSuites = Seq(
      "rvtng.flexvec.FlexVecInstructionThroughputSpec",
      "rvtng.flexvec.FlexVecAttentionSpec",
      "rvtng.flexvec.FlexVecActivationSpec",
      "rvtng.flexvec.FlexVecRadixSortSpec"
    )
    private val chiselSimConfigProperties = Seq("emitVcd", "emitFst")

    override def mvnDeps = super.mvnDeps() ++ Seq(
      v.scalatest,
    )
    override def forkArgs = super.forkArgs()
    def testFramework = "org.scalatest.tools.Framework"

    override def testOnly(args: String*) = {
      // Mill consumes joined -D options as its own --define values even when
      // they appear after testOnly's `--`. Restore the ChiselSim waveform
      // options as ScalaTest runner arguments so the documented CLI keeps
      // populating HasCliOptions' configMap.
      val forwarded = chiselSimConfigProperties.flatMap { name =>
        sys.props.get(name).map(value => s"-D$name=$value")
      }.filterNot(args.contains)
      val testArgs =
        if (forwarded.isEmpty || args.contains("--")) args ++ forwarded
        else args ++ Seq("--") ++ forwarded
      super.testOnly(testArgs*)
    }

    override def testForkGrouping = Task {
      val classes = discoveredTestClasses()
      if (sys.env.get("RVTNG_FLEXVEC_PARALLEL").contains("1")) {
        val integration = flexVecIntegrationSuites
          .filter(classes.contains)
          .map(Seq(_))
        val remaining = classes.filterNot(flexVecIntegrationSuites.contains)
        (if (remaining.nonEmpty) Seq(remaining) else Seq.empty) ++ integration
      } else {
        Seq(classes)
      }
    }
  }
}
