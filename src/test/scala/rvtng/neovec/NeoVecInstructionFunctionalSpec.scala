package rvtng.neovec

import java.nio.file.Files
import java.util.concurrent.ConcurrentHashMap
import org.scalatest.flatspec.AnyFlatSpec
import scala.jdk.CollectionConverters._
import scala.util.control.NonFatal

/** One cached NeoVecTop executable, one isolated simulation per architectural program. */
class NeoVecInstructionFunctionalSpec extends AnyFlatSpec with rvtng.ParallelChiselSim {
  behavior of "MACRO instructions through NeoVecTop"

  private lazy val compiledTop = compileCached("neovec-macro-functional", new NeoVecTop(NeoVecTestProgram.params))

  it should "execute every MACRO format against independent Scala expectations" in {
    val all = NeoVecMacroCases.all
    assert(all.size == 412, s"MACRO coverage changed: ${all.size}; update the coverage audit")
    assert(all.count(_.rtlImplemented) == 338, "update the implemented/decode-only format audit")
    assert(all.map(_.name).distinct.size == all.size, "duplicate scenario names")
    val filter = sys.env.getOrElse("RVTNG_MACRO_FUNCTIONAL_FILTER", "")
    val includeDecodeOnly = sys.env.get("RVTNG_MACRO_INCLUDE_DECODE_ONLY").contains("1")
    val selected = all.filter(s => (s.rtlImplemented || includeDecodeOnly) && s.name.contains(filter))
    assert(selected.nonEmpty, s"RVTNG_MACRO_FUNCTIONAL_FILTER=$filter selected no cases")
    val reportDirectory = svsim.Workspace.getProjectRootOrCwd.resolve("build/neovec-functional")
      .resolve(if (filter.isEmpty) (if (includeDecodeOnly) "all" else "supported")
        else filter.replaceAll("[^A-Za-z0-9_.-]", "-"))
    Files.createDirectories(reportDirectory)
    Files.deleteIfExists(reportDirectory.resolve("simulator-error.txt"))
    selected.foreach(s => NeoVecTestProgram.export(s, reportDirectory.resolve("vectors").resolve(s.name)))
    info(s"running ${selected.size}/${all.size} MACRO programs; report: $reportDirectory")
    val rtlErrors = new ConcurrentHashMap[String, String]()
    val rows = new ConcurrentHashMap[String, Vector[String]]()
    var simulatorError = Option.empty[Throwable]
    try compiledTop.runParallel(selected.map { scenario =>
      scenario.name -> { (dut: NeoVecTop) =>
        var rtl = "PASS"
        var detail = ""
        try NeoVecTestProgram.run(dut, scenario)
        catch { case NonFatal(error) =>
          rtl = "FAIL"
          detail = Option(error.getMessage).getOrElse(error.toString)
          rtlErrors.put(scenario.name, detail)
        }
        rows.put(scenario.name, Vector(scenario.name, if (scenario.rtlImplemented) "implemented" else "decode-only", rtl, detail))
        ()
      }
    }: _*)
    catch { case NonFatal(error) => simulatorError = Some(error) }
    def csv(value: String): String = "\"" + value.replace("\"", "\"\"").replace('\n', ' ').replace('\r', ' ') + "\""
    val report = Vector(Vector("scenario", "rtl_support", "rtl", "rtl_detail")) ++
      selected.map(s => Option(rows.get(s.name)).getOrElse(Vector(s.name,
        if (s.rtlImplemented) "implemented" else "decode-only", "ERROR", "simulation aborted")))
    Files.writeString(reportDirectory.resolve("results.csv"), report.map(_.map(csv).mkString(",")).mkString("\n") + "\n")
    simulatorError.foreach(error => Files.writeString(reportDirectory.resolve("simulator-error.txt"), error.toString))
    val counts = report.tail.groupMapReduce(_(2))(_ => 1)(_ + _)
    info(s"RTL results: $counts")
    val failures = rtlErrors.asScala.toVector.sortBy(_._1)
    assert(failures.isEmpty && simulatorError.isEmpty && rows.size() == selected.size,
      s"${failures.size} RTL failures; see $reportDirectory/results.csv\n" +
        failures.take(20).map { case (name, error) => s"$name: ${error.take(200)}" }.mkString("\n"))
  }
}
