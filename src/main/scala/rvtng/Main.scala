package rvtng

import scala.io.Source

import chisel3._
import _root_.circt.stage.ChiselStage

import mainargs._

import org.chipsalliance.cde.config.{Config, Parameters}
import freechips.rocketchip.diplomacy.LazyModule
import xs.utils._
import java.io.File

object Main {
  @main def _main(
      @arg(
        name = "top",
        doc = "top Module or LazyModule"
      ) top: String = "top.RVTNGTestTop",
      @arg(
        name = "repl-seq-mem",
        doc = "replace sequential memory"
      ) replSeqMem: String = "false"
  ) = {
    val output_path = os.pwd / "generated" / top
    println()
    val filelist_path = output_path / "filelist.f"
    val includelist_path = output_path / "includelist.f"

    os.remove.all(output_path)
    ChiselStage.emitSystemVerilog(
      Class
        .forName("rvtng." + top)
        .getConstructor()
        .newInstance() match {
        case m: RawModule   => m
        case lm: LazyModule => LazyModule(lm).module
      },
      firtoolOpts = Array(
        "--disable-annotation-unknown",
        "--strip-debug-info",
        "--preserve-aggregate=vec",
        "--split-verilog",
        "--preserve-values=named",
        s"-o=${output_path.toString()}"
      ) ++ (if (replSeqMem.toBoolean)
              Array("--repl-seq-mem", s"--repl-seq-mem-file=${top}.mem.conf")
            else Array())
    )
    freechips.rocketchip.util.ElaborationArtefacts.files.foreach {
      case (ext, contents) =>
        os.write.over(
          output_path / s"${top}.${ext}",
          contents()
        )
    }
    
    // Generated XS Files
    FileRegisters.write(output_path.toString())
  }

  def main(args: Array[String]): Unit = ParserForMethods(this).runOrExit(args)
}
