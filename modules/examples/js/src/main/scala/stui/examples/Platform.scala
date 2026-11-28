package stui.examples

import scala.annotation.unused
import scala.scalajs.js
import scala.scalajs.js.annotation.JSGlobal
import scala.util.Try

/** The members of Node's `process` the examples need, typed just enough (`process` is a global, so `@JSGlobal` keeps the examples
  * module-kind-agnostic, the M2c recipe). `getBuiltinModule` (Node 20.16, or 22.3 and later) reaches `fs` without `require` or `import`, so the
  * module kind stays free here as well.
  */
@js.native
@JSGlobal("process")
private object DemoProcess extends js.Object {

  def argv: js.Array[String] = js.native

  def exit(code: Int): Unit = js.native

  def cwd(): String = js.native

  def getBuiltinModule(id: String): js.Any = js.native

}

/** The two calls of Node's `fs` module the file browser makes. */
@js.native
private trait NodeFs extends js.Object {

  def readdirSync(path: String, options: js.Object): js.Array[NodeDirent] = js.native

  def statSync(path: String): NodeStats = js.native

}

/** A directory entry from `readdirSync` with `withFileTypes`. */
@js.native
private trait NodeDirent extends js.Object {

  def name: String = js.native

  def isDirectory(): Boolean = js.native

  def isFile(): Boolean = js.native

}

/** The parts of `fs.Stats` the file browser reads. */
@js.native
private trait NodeStats extends js.Object {

  def size: Double = js.native

  def isDirectory(): Boolean = js.native

  def isFile(): Boolean = js.native

}

/** What the examples need from Node: the arguments from `process.argv` (the main-module initializer passes no arguments to `main`, so
  * `args` is ignored), the process exit, the working directory, and a directory listing over `fs`.
  *
  * @author Kevin Lee
  * @since 2026-09-05
  */
object Platform {

  /** The arguments after the script. */
  def arguments(@unused args: Array[String]): Vector[String] = DemoProcess.argv.toVector.drop(2)

  /** Ends the process with the code. */
  def exit(code: Int): Unit = DemoProcess.exit(code)

  /** The working directory. */
  def workingDirectory: String = DemoProcess.cwd()

  /* getBuiltinModule returns an untyped module object, typed here once as the facade */
  @SuppressWarnings(Array("org.wartremover.warts.AsInstanceOf"))
  private lazy val fs: NodeFs = DemoProcess.getBuiltinModule("fs").asInstanceOf[NodeFs] // scalafix:ok DisableSyntax.asInstanceOf

  /** The entries of the directory at `path`, or the error message (M3e, issue 37). */
  val listing: Files.Listing = path =>
    Try(fs.readdirSync(path, js.Dynamic.literal(withFileTypes = true)).toVector.map(entryOf(path, _)))
      .toEither
      .left
      .map(Files.messageOf)

  /* Each entry is classified by `statSync`, which follows symbolic links as `java.nio.file` does on the JVM and Native (a `Dirent`
   * describes the link itself), and inside its own `Try`, so an entry that cannot be stated (a broken link, a permission error) is
   * `Other` and the rest of the directory still lists. */
  private def entryOf(parent: String, dirent: NodeDirent): Files.Entry =
    Try(fs.statSync(Files.childOf(parent, dirent.name))).toOption match {
      case Some(stats) if stats.isDirectory() => Files.Entry(dirent.name, Files.EntryKind.Directory, 0L)
      case Some(stats) if stats.isFile() => Files.Entry(dirent.name, Files.EntryKind.File, stats.size.toLong)
      case _ => Files.Entry(dirent.name, Files.EntryKind.Other, 0L)
    }

}
