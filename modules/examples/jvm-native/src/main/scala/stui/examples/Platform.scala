package stui.examples

import java.io.IOException
import java.nio.file.{FileSystemException, Files as NioFiles, Path, Paths}
import java.nio.file.attribute.BasicFileAttributes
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

  /** The error text of a listing: the `java.nio.file` exceptions carry only the path as their message, so the class name and the
    * reason are added, and any other `IOException` (Scala Native reports some errors, a link loop among them, as a plain one) gets its
    * class name in front.
    */
  private[examples] def messageOf(error: Throwable): String = error match {
    case e: FileSystemException =>
      /* the reason goes before the path, so a one-row footer that cuts a long path still shows why */
      val reason = Option(e.getReason).fold("")(r => s" ($r)")
      s"${e.getClass.getSimpleName}$reason: ${Option(e.getFile).getOrElse("")}"
    case e: IOException => s"${e.getClass.getSimpleName}: ${Files.messageOf(e)}"
    case other => Files.messageOf(other)
  }

  /* One attribute read per entry, following symbolic links (as Node's `statSync` does), inside its own `Try`: an entry that cannot be
   * read (a broken link, a permission error, a file deleted after the directory was read) is `Other` and the rest still lists. */
  private def entryOf(child: Path): Files.Entry = {
    val name = Option(child.getFileName).fold(child.toString)(_.toString)
    Try(NioFiles.readAttributes(child, classOf[BasicFileAttributes])).toOption match {
      case Some(attributes) if attributes.isDirectory => Files.Entry(name, Files.EntryKind.Directory, 0L)
      case Some(attributes) if attributes.isRegularFile => Files.Entry(name, Files.EntryKind.File, attributes.size)
      case _ => Files.Entry(name, Files.EntryKind.Other, 0L)
    }
  }

}
