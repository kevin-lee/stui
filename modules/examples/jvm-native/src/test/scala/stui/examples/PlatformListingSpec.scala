package stui.examples

import cats.syntax.all.*
import hedgehog.*
import hedgehog.runner.*
import stui.examples.Files.{Entry, EntryKind}
import stui.testkit.Assertions

import java.nio.file.{Files as NioFiles, Path}

/** The JVM and Native directory listing over `java.nio.file` (M3e, issue 37): kinds and sizes of real entries in a temporary
  * directory this spec creates and removes, the error of a missing directory, and an absolute working directory.
  *
  * @author Kevin Lee
  * @since 2026-11-28
  */
object PlatformListingSpec extends Properties {

  /* the fixture: a directory, a five-byte file, and nothing else, removed afterwards */
  private def withFixture(check: Path => Result): Result = {
    val root   = NioFiles.createTempDirectory("stui-listing")
    val sub    = NioFiles.createDirectory(root.resolve("sub"))
    val file   = NioFiles.write(root.resolve("f.txt"), "hello".getBytes("UTF-8"))
    val result = check(root)
    List(file, sub, root).foreach(path => NioFiles.deleteIfExists(path): Unit)
    result
  }

  override def tests: List[Test] = List(
    example(
      "a directory lists its entries with their kinds and sizes",
      withFixture(root =>
        Assertions.eqv(
          Platform.listing(root.toString).map(Files.sorted),
          Vector(Entry("sub", EntryKind.Directory, 0L), Entry("f.txt", EntryKind.File, 5L)).asRight[String],
        )
      ),
    ),
    example(
      "a missing directory is an error",
      withFixture(root => Result.assert(Platform.listing(root.resolve("missing").toString).isLeft).log("listed a missing directory")),
    ),
    example(
      "the working directory is absolute",
      Result.assert(Platform.workingDirectory.startsWith("/")).log(Platform.workingDirectory),
    ),
  )

}
