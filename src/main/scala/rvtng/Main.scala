package rvtng

import chisel3._
import _root_.circt.stage.ChiselStage

import mainargs._

import org.chipsalliance.cde.config.{Config, Parameters}
import freechips.rocketchip.diplomacy.LazyModule
import xs.utils._
import java.nio.file.Files

object Main {
  @main def _main(
      @arg(
        name = "top",
        doc = "top Module or LazyModule"
      ) top: String = "top.RVTNGTestTop",
      @arg(
        name = "module-prefix",
        doc = "prefix added to generated Chisel module names"
      ) modulePrefix: String = "",
      @arg(
        name = "repl-seq-mem",
        doc = "replace sequential memory"
      ) replSeqMem: String = "false"
  ) = {
    val generatedRoot = os.pwd / "generated"
    val outputPath = generatedRoot / top
    os.makeDir.all(generatedRoot)
    val stagingNio = Files.createTempDirectory(
      generatedRoot.toNIO,
      s".${top.replaceAll("[^A-Za-z0-9._-]", "_")}-"
    )
    val stagingPath = os.Path(stagingNio.toAbsolutePath.toString)

    println()
    try {
      ChiselStage.emitSystemVerilog(
        withModulePrefix(modulePrefix, includeSeparator = false) {
          Class
            .forName("rvtng." + top)
            .getConstructor()
            .newInstance() match {
            case m: RawModule   => m
            case lm: LazyModule => LazyModule(lm).module
          }
        },
        firtoolOpts = Array(
          "--disable-annotation-unknown",
          "--strip-debug-info",
          "--preserve-aggregate=vec",
          "--split-verilog",
          "--emit-separate-always-blocks",
          "--preserve-values=named",
          s"-o=${stagingPath.toString()}"
        ) ++ (if (replSeqMem.toBoolean)
                Array(
                  "--repl-seq-mem",
                  s"--repl-seq-mem-file=${(stagingPath / s"${top}.mem.conf").toString()}"
                )
              else Array())
      )
      freechips.rocketchip.util.ElaborationArtefacts.files.foreach {
        case (ext, contents) =>
          os.write.over(
            stagingPath / s"${top}.${ext}",
            contents()
          )
      }

      // 中断源编号随启用单元变化，随 RTL 一同导出，供软件和 cmodel 对照。
      if (rvtng.utils.RVTIntPlacer.placed.nonEmpty) {
        rvtng.utils.RVTIntHandler.exportCsv((stagingPath / s"${top}.interrupts.csv").toString)
      }

      FileRegisters.write(stagingPath.toString())
      val result = GeneratedTree.sync(stagingNio, outputPath.toNIO)
      println(
        s"Generated RTL sync: ${result.updated} updated, " +
          s"${result.unchanged} unchanged, ${result.removed} removed"
      )
    } finally {
      os.remove.all(stagingPath)
    }
  }

  def main(args: Array[String]): Unit = ParserForMethods(this).runOrExit(args)
}
