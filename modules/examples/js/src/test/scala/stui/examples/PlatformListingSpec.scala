package stui.examples

import cats.syntax.all.*
import hedgehog.*
import hedgehog.runner.*
import stui.examples.Files.{Entry, EntryKind}
import stui.testkit.Assertions

import scala.scalajs.js

/** The `fs` calls this spec makes to build and remove its fixture. */
@js.native
private trait FixtureFs extends js.Object {

  def mkdtempSync(prefix: String): String = js.native

  def mkdirSync(path: String): js.Any = js.native

  def writeFileSync(path: String, data: String): Unit = js.native

  def rmSync(path: String, options: js.Object): Unit = js.native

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

  /* the fixture: a directory, a five-byte file, and nothing else, removed afterwards */
  private def withFixture(check: String => Result): Result = {
    val root   = fs.mkdtempSync(Files.childOf(os.tmpdir(), "stui-listing-"))
    fs.mkdirSync(Files.childOf(root, "sub")): Unit
    fs.writeFileSync(Files.childOf(root, "f.txt"), "hello")
    val result = check(root)
    fs.rmSync(root, js.Dynamic.literal(recursive = true, force = true))
    result
  }

  override def tests: List[Test] = List(
    example(
      "a directory lists its entries with their kinds and sizes",
      withFixture(root =>
        Assertions.eqv(
          Platform.listing(root).map(Files.sorted),
          Vector(Entry("sub", EntryKind.Directory, 0L), Entry("f.txt", EntryKind.File, 5L)).asRight[String],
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
