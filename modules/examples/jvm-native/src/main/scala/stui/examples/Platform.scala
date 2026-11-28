package stui.examples

import java.nio.file.{FileSystemException, Files as NioFiles, Path, Paths}
import scala.jdk.CollectionConverters.*
import scala.util.{Try, Using}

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
      .map(messageOf)

  /** The `java.nio.file` exceptions carry only the path as their message, so the class name and the reason are added. */
  private def messageOf(error: Throwable): String = error match {
    case e: FileSystemException =>
      val reason = Option(e.getReason).fold("")(r => s" ($r)")
      s"${e.getClass.getSimpleName}: ${Option(e.getFile).getOrElse("")}$reason"
    case other => Files.messageOf(other)
  }

  /* `isDirectory` and `isRegularFile` follow symbolic links, and each entry is classified inside its own `Try`, so an entry whose size
   * cannot be read (deleted after the directory was read) is `Other` and the rest of the directory still lists. */
  private def entryOf(child: Path): Files.Entry = {
    val name = Option(child.getFileName).fold(child.toString)(_.toString)
    Try {
      if (NioFiles.isDirectory(child)) Files.Entry(name, Files.EntryKind.Directory, 0L)
      else if (NioFiles.isRegularFile(child)) Files.Entry(name, Files.EntryKind.File, NioFiles.size(child))
      else Files.Entry(name, Files.EntryKind.Other, 0L)
    }.getOrElse(Files.Entry(name, Files.EntryKind.Other, 0L))
  }

}
