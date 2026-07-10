package rvtng

import java.nio.file.attribute.FileTime
import java.nio.file.Files
import org.scalatest.flatspec.AnyFlatSpec

class GeneratedTreeSpec extends AnyFlatSpec {
  behavior of "GeneratedTree"

  it should "preserve unchanged files and update only changed paths" in {
    val root = Files.createTempDirectory("generated-tree-spec-")
    val staging = root.resolve("staging")
    val target = root.resolve("target")

    try {
      Files.createDirectories(staging.resolve("nested"))
      Files.createDirectories(target.resolve("stale"))

      Files.writeString(staging.resolve("same.sv"), "same\n")
      Files.writeString(staging.resolve("changed.sv"), "new\n")
      Files.writeString(staging.resolve("nested/new.sv"), "new file\n")
      Files.writeString(staging.resolve("filelist.f"), "same.sv\nchanged.sv\nnested/new.sv\n")

      Files.writeString(target.resolve("same.sv"), "same\n")
      Files.writeString(target.resolve("changed.sv"), "old\n")
      Files.writeString(target.resolve("stale/old.sv"), "stale\n")
      val oldTimestamp = FileTime.fromMillis(123456789L)
      Files.setLastModifiedTime(target.resolve("same.sv"), oldTimestamp)

      val result = GeneratedTree.sync(staging, target)

      assert(result.updated == 3)
      assert(result.unchanged == 1)
      assert(result.removed == 1)
      assert(Files.getLastModifiedTime(target.resolve("same.sv")) == oldTimestamp)
      assert(Files.readString(target.resolve("changed.sv")) == "new\n")
      assert(Files.readString(target.resolve("nested/new.sv")) == "new file\n")
      assert(!Files.exists(target.resolve("stale/old.sv")))
      assert(!Files.exists(target.resolve("stale")))
    } finally {
      if (Files.exists(root)) {
        val paths = Files.walk(root)
        try paths.sorted(java.util.Comparator.reverseOrder()).forEach(Files.deleteIfExists(_))
        finally paths.close()
      }
    }
  }

  it should "reject an incomplete staging tree without changing the target" in {
    val root = Files.createTempDirectory("generated-tree-invalid-spec-")
    val staging = root.resolve("staging")
    val target = root.resolve("target")

    try {
      Files.createDirectories(staging)
      Files.createDirectories(target)
      Files.writeString(staging.resolve("filelist.f"), "missing.sv\n")
      Files.writeString(target.resolve("existing.sv"), "keep\n")

      val error = intercept[IllegalArgumentException] {
        GeneratedTree.sync(staging, target)
      }

      assert(error.getMessage.contains("Missing generated file"))
      assert(Files.readString(target.resolve("existing.sv")) == "keep\n")
    } finally {
      if (Files.exists(root)) {
        val paths = Files.walk(root)
        try paths.sorted(java.util.Comparator.reverseOrder()).forEach(Files.deleteIfExists(_))
        finally paths.close()
      }
    }
  }
}
