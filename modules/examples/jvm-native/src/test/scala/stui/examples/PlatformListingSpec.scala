package stui.examples

import cats.syntax.all.*
import hedgehog.*
import hedgehog.runner.*
import stui.examples.Files.{Entry, EntryKind}
import stui.testkit.Assertions

import java.io.IOException
import java.nio.file.{FileSystemException, Files as NioFiles, Path}
import scala.util.Try

/** The JVM and Native directory listing over `java.nio.file` (M3e, issue 37): kinds and sizes of real entries in a temporary
  * directory this spec creates and removes, the error of a missing directory, and an absolute working directory.
  *
  * @author Kevin Lee
  * @since 2026-11-28
  */
object PlatformListingSpec extends Properties {

  /* the fixture: a directory, a five-byte file, a link to each, and a broken link, built and checked inside one `Try` and removed
   * afterwards even when building or checking throws */
  private def withFixture(check: Path => Result): Result = {
    val root    = NioFiles.createTempDirectory("stui-listing")
    val paths   = List("ld", "lf", "broken", "f.txt", "sub").map(name => root.resolve(name))
    val result  = Try {
      NioFiles.createDirectory(root.resolve("sub")): Unit
      NioFiles.write(root.resolve("f.txt"), "hello".getBytes("UTF-8")): Unit
      NioFiles.createSymbolicLink(root.resolve("ld"), root.resolve("sub")): Unit
      NioFiles.createSymbolicLink(root.resolve("lf"), root.resolve("f.txt")): Unit
      NioFiles.createSymbolicLink(root.resolve("broken"), root.resolve("nope")): Unit
      check(root)
    }
    val cleaned = Try((root :: paths.reverse).reverse.foreach(path => NioFiles.deleteIfExists(path): Unit))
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
          case Left(message) =>
            Result
              .assert(message.startsWith("NoSuchFileException: ") && message.endsWith(root.resolve("missing").toString))
              .log(message)
          case Right(entries) => Result.failure.log(s"listed a missing directory: ${entries.show}")
        }
      ),
    ),
    example(
      "the error text names the exception class, the file, and the reason",
      Result.all(
        List(
          Assertions.eqv(Platform.messageOf(new FileSystemException("/a/b", "", "busy")), "FileSystemException (busy): /a/b"),
          Assertions.eqv(Platform.messageOf(new IOException("loop")), "IOException: loop"),
        )
      ),
    ),
    example(
      "the working directory is absolute",
      Result.assert(Platform.workingDirectory.startsWith("/")).log(Platform.workingDirectory),
    ),
  )

}
