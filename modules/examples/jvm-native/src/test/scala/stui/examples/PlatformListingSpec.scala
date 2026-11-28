package stui.examples

import cats.syntax.all.*
import hedgehog.*
import hedgehog.runner.*
import stui.examples.Files.{Entry, EntryKind}
import stui.testkit.Assertions

import java.nio.file.{Files as NioFiles, Path}
import scala.util.Try

/** The JVM and Native directory listing over `java.nio.file` (M3e, issue 37): kinds and sizes of real entries in a temporary
  * directory this spec creates and removes, the error of a missing directory, and an absolute working directory.
  *
  * @author Kevin Lee
  * @since 2026-11-28
  */
object PlatformListingSpec extends Properties {

  /* the fixture: a directory, a five-byte file, a link to each, and a broken link, removed afterwards even when the check throws */
  private def withFixture(check: Path => Result): Result = {
    val root   = NioFiles.createTempDirectory("stui-listing")
    val sub    = NioFiles.createDirectory(root.resolve("sub"))
    val file   = NioFiles.write(root.resolve("f.txt"), "hello".getBytes("UTF-8"))
    val links  = List(
      NioFiles.createSymbolicLink(root.resolve("ld"), sub),
      NioFiles.createSymbolicLink(root.resolve("lf"), file),
      NioFiles.createSymbolicLink(root.resolve("broken"), root.resolve("nope")),
    )
    val result = Try(check(root))
    (links ++ List(file, sub, root)).foreach(path => NioFiles.deleteIfExists(path): Unit)
    result.fold(error => Result.failure.log(s"the check threw ${error.toString}"), identity)
  }

  override def tests: List[Test] = List(
    example(
      "a directory lists its entries with their kinds and sizes, links followed and a broken link as other",
      withFixture(root =>
        Assertions.eqv(
          Platform.listing(root.toString).map(Files.sorted),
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
      "a missing directory is an error that names the exception and the path",
      withFixture(root =>
        Platform.listing(root.resolve("missing").toString) match {
          case Left(message) => Result.assert(message.startsWith("NoSuchFileException: ")).log(message)
          case Right(entries) => Result.failure.log(s"listed a missing directory: ${entries.show}")
        }
      ),
    ),
    example(
      "the working directory is absolute",
      Result.assert(Platform.workingDirectory.startsWith("/")).log(Platform.workingDirectory),
    ),
  )

}
