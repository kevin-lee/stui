package stui.examples

import cats.syntax.all.*
import hedgehog.*
import hedgehog.runner.*
import stui.examples.Files.{Entry, EntryKind}
import stui.testkit.Assertions

import scala.scalajs.js
import scala.util.Try

/** The `fs` calls this spec makes to build and remove its fixture. */
@js.native
private trait FixtureFs extends js.Object {

  def mkdtempSync(prefix: String): String = js.native

  def mkdirSync(path: String): js.Any = js.native

  def writeFileSync(path: String, data: String): Unit = js.native

  def rmSync(path: String, options: js.Object): Unit = js.native

  def symlinkSync(target: String, path: String): Unit = js.native

}

/** The one `os` call this spec makes. */
@js.native
private trait FixtureOs extends js.Object {

  def tmpdir(): String = js.native

}

/** The Node directory listing over `fs` (M3e, issue 37): kinds and sizes of real entries in a temporary directory this spec creates
  * and removes, the error of a missing directory, and an absolute working directory.
  *
  * @author Kevin Lee
  * @since 2026-11-28
  */
object PlatformListingSpec extends Properties {

  /* the modules are untyped objects, typed here once as the fixture facades */
  @SuppressWarnings(Array("org.wartremover.warts.AsInstanceOf"))
  private lazy val fs: FixtureFs = DemoProcess.getBuiltinModule("fs").asInstanceOf[FixtureFs] // scalafix:ok DisableSyntax.asInstanceOf

  @SuppressWarnings(Array("org.wartremover.warts.AsInstanceOf"))
  private lazy val os: FixtureOs = DemoProcess.getBuiltinModule("os").asInstanceOf[FixtureOs] // scalafix:ok DisableSyntax.asInstanceOf

  /* the fixture: a directory, a five-byte file, a link to each, and a broken link, built and checked inside one `Try` and removed
   * afterwards inside a second `Try`, so a throw while building, checking, or removing is a failure, not an exception */
  private def withFixture(check: String => Result): Result = {
    val root    = fs.mkdtempSync(Files.childOf(os.tmpdir(), "stui-listing-"))
    val result  = Try {
      fs.mkdirSync(Files.childOf(root, "sub")): Unit
      fs.writeFileSync(Files.childOf(root, "f.txt"), "hello")
      fs.symlinkSync(Files.childOf(root, "sub"), Files.childOf(root, "ld"))
      fs.symlinkSync(Files.childOf(root, "f.txt"), Files.childOf(root, "lf"))
      fs.symlinkSync(Files.childOf(root, "nope"), Files.childOf(root, "broken"))
      check(root)
    }
    val cleaned = Try(fs.rmSync(root, js.Dynamic.literal(recursive = true, force = true)))
    Result.all(
      List(
        result.fold(error => Result.failure.log(s"the fixture or the check threw ${error.toString}"), identity),
        cleaned.fold(error => Result.failure.log(s"the cleanup threw ${error.toString}"), _ => Result.success),
      )
    )
  }

  override def tests: List[Test] = List(
    example(
      "a directory lists its entries with their kinds and sizes, links followed and a broken link as other",
      withFixture(root =>
        Assertions.eqv(
          Platform.listing(root).map(Files.sorted),
          Vector(
            Entry("ld", EntryKind.Directory, 0L),
            Entry("sub", EntryKind.Directory, 0L),
            Entry("broken", EntryKind.Other, 0L),
            Entry("f.txt", EntryKind.File, 5L),
            Entry("lf", EntryKind.File, 5L),
          ).asRight[String],
        )
      ),
    ),
    example(
      "a missing directory is an error",
      withFixture(root => Result.assert(Platform.listing(Files.childOf(root, "missing")).isLeft).log("listed a missing directory")),
    ),
    example(
      "the working directory is absolute",
      Result.assert(Platform.workingDirectory.startsWith("/")).log(Platform.workingDirectory),
    ),
  )

}
