package rvtng

import java.nio.file.{
  AtomicMoveNotSupportedException,
  DirectoryNotEmptyException,
  Files,
  LinkOption,
  Path,
  StandardCopyOption,
  StandardOpenOption
}
import java.nio.channels.FileChannel
import java.util.concurrent.ConcurrentHashMap
import java.util.concurrent.locks.ReentrantLock
import scala.jdk.CollectionConverters._

private[rvtng] object GeneratedTree {
  final case class SyncResult(updated: Int, unchanged: Int, removed: Int)

  private val manifestNames = Set("filelist.f", "includelist.f")
  private val localLocks = new ConcurrentHashMap[Path, ReentrantLock]()

  def sync(staging: Path, target: Path): SyncResult = {
    val normalizedStaging = staging.toAbsolutePath.normalize()
    val normalizedTarget = target.toAbsolutePath.normalize()
    require(Files.isDirectory(normalizedStaging), s"Staging directory does not exist: $staging")
    validateManifest(normalizedStaging)

    val targetParent = normalizedTarget.getParent
    require(targetParent != null, s"Target directory must have a parent: $target")
    Files.createDirectories(targetParent)
    val lockPath = targetParent.resolve(s".${normalizedTarget.getFileName}.lock")
    val localLock = localLocks.computeIfAbsent(normalizedTarget, _ => new ReentrantLock())
    localLock.lock()
    try {
      val channel = FileChannel.open(lockPath, StandardOpenOption.CREATE, StandardOpenOption.WRITE)
      try {
        val fileLock = channel.lock()
        try syncLocked(normalizedStaging, normalizedTarget)
        finally fileLock.release()
      } finally channel.close()
    } finally localLock.unlock()
  }

  private def syncLocked(staging: Path, target: Path): SyncResult = {
    require(!exists(target) || Files.isDirectory(target), s"Target is not a directory: $target")

    Files.createDirectories(target)

    val stagedPaths = walk(staging)
    val stagedFiles = stagedPaths.filter(path => Files.isRegularFile(path, LinkOption.NOFOLLOW_LINKS))
    val stagedDirs = stagedPaths.filter(path => Files.isDirectory(path, LinkOption.NOFOLLOW_LINKS))
    val (stagedManifests, stagedRegularFiles) = stagedFiles.partition { path =>
      manifestNames(staging.relativize(path).getFileName.toString)
    }
    val stagedFileRels = stagedFiles.map(staging.relativize).toSet
    val stagedDirRels = stagedDirs.map(staging.relativize).toSet

    var removed = 0

    stagedDirRels.toSeq
      .filterNot(_.toString.isEmpty)
      .sortBy(_.getNameCount)
      .foreach { relative =>
        val destination = target.resolve(relative)
        if (exists(destination) && !Files.isDirectory(destination, LinkOption.NOFOLLOW_LINKS)) {
          deleteTree(destination)
          removed += 1
        }
        Files.createDirectories(destination)
      }

    var updated = 0
    var unchanged = 0

    def install(files: Seq[Path]): Unit =
      files.foreach { source =>
        val relative = staging.relativize(source)
        val destination = target.resolve(relative)

        if (sameContents(source, destination)) {
          unchanged += 1
        } else {
          if (exists(destination) && Files.isDirectory(destination, LinkOption.NOFOLLOW_LINKS)) {
            deleteTree(destination)
            removed += 1
          }
          Files.createDirectories(destination.getParent)
          moveReplacing(source, destination)
          updated += 1
        }
      }

    install(stagedRegularFiles)

    walk(target)
      .filter(path => path != target)
      .filterNot(path => Files.isDirectory(path, LinkOption.NOFOLLOW_LINKS))
      .filterNot(path => stagedFileRels(target.relativize(path)))
      .foreach { path =>
        Files.deleteIfExists(path)
        removed += 1
      }

    walk(target)
      .filter(path => path != target)
      .filter(path => Files.isDirectory(path, LinkOption.NOFOLLOW_LINKS))
      .sortBy(_.getNameCount)(Ordering.Int.reverse)
      .filterNot(path => stagedDirRels(target.relativize(path)))
      .foreach { path =>
        try Files.deleteIfExists(path)
        catch { case _: DirectoryNotEmptyException => () }
      }

    install(stagedManifests)

    SyncResult(updated, unchanged, removed)
  }

  private def validateManifest(staging: Path): Unit = {
    val filelist = staging.resolve("filelist.f")
    require(
      Files.isRegularFile(filelist, LinkOption.NOFOLLOW_LINKS),
      s"Generated staging tree is missing filelist.f: $staging"
    )
    Files.readAllLines(filelist).asScala.iterator.map(_.trim).filter(_.nonEmpty).foreach { entry =>
      val relative = Path.of(entry).normalize()
      require(
        !relative.isAbsolute && relative.getNameCount > 0 && !relative.startsWith(".."),
        s"Invalid path in $filelist: $entry"
      )
      val source = staging.resolve(relative).normalize()
      require(
        source.startsWith(staging) && Files.isRegularFile(source, LinkOption.NOFOLLOW_LINKS),
        s"Missing generated file listed by $filelist: $entry"
      )
    }
  }

  private def walk(root: Path): Vector[Path] = {
    if (!exists(root)) {
      Vector.empty
    } else {
      val stream = Files.walk(root)
      try stream.iterator().asScala.toVector
      finally stream.close()
    }
  }

  private def sameContents(source: Path, destination: Path): Boolean =
    Files.isRegularFile(destination, LinkOption.NOFOLLOW_LINKS) &&
      Files.size(source) == Files.size(destination) &&
      Files.mismatch(source, destination) == -1L

  private def moveReplacing(source: Path, destination: Path): Unit = {
    try {
      Files.move(
        source,
        destination,
        StandardCopyOption.ATOMIC_MOVE,
        StandardCopyOption.REPLACE_EXISTING
      )
    } catch {
      case _: AtomicMoveNotSupportedException =>
        Files.move(source, destination, StandardCopyOption.REPLACE_EXISTING)
    }
  }

  private def deleteTree(path: Path): Unit =
    walk(path).sortBy(_.getNameCount)(Ordering.Int.reverse).foreach(Files.deleteIfExists)

  private def exists(path: Path): Boolean = Files.exists(path, LinkOption.NOFOLLOW_LINKS)
}
