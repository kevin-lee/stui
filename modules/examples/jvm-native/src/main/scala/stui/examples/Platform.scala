package stui.examples

import java.nio.file.{Files as NioFiles, Path, Paths}
import scala.jdk.CollectionConverters.*
import scala.util.Using

/** What the examples need from the JVM and Native platforms: the command-line arguments, the process exit, the working directory, and
  * a directory listing over `java.nio.file` (the Scala Native 0.5 javalib provides the same classes).
  *
  * @author Kevin Lee
  * @since 2026-09-05
  */
object Platform {

  /** The command-line arguments. */
  def arguments(args: Array[String]): Vector[String] = args.toVector

  /** Ends the process with the code. */
  def exit(code: Int): Unit = sys.exit(code)

  /** The absolute, normalised working directory. */
  def workingDirectory: String = Paths.get("").toAbsolutePath.normalize.toString

  /** The entries of the directory at `path`, or the error message (M3e, issue 37). */
  val listing: Files.Listing = path =>
    Using(NioFiles.newDirectoryStream(Paths.get(path)))(stream => stream.iterator().asScala.map(entryOf).toVector)
      .toEither
      .left
      .map(Files.messageOf)

  private def entryOf(child: Path): Files.Entry = {
    val name = Option(child.getFileName).fold(child.toString)(_.toString)
    if (NioFiles.isDirectory(child)) Files.Entry(name, Files.EntryKind.Directory, 0L)
    else if (NioFiles.isRegularFile(child)) Files.Entry(name, Files.EntryKind.File, NioFiles.size(child))
    else Files.Entry(name, Files.EntryKind.Other, 0L)
  }

}
