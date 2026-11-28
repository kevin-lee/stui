package stui.examples

import cats.syntax.all.*
import hedgehog.*
import hedgehog.runner.*
import refined4s.types.numeric.NonNegInt
import stui.app.{AppEnv, Simulator}
import stui.core.buffer.Buffer
import stui.core.capability.Capabilities
import stui.core.event.{Event, KeyCode, KeyEvent, KeyEventKind, KeyModifier, KeyModifiers}
import stui.core.geometry.Size
import stui.core.spi.ScreenMode
import stui.examples.Files.{Entry, EntryKind}
import stui.testkit.{Assertions, ManualScheduler}

import scala.concurrent.duration.*

/** The file browser tested through the public simulator over an in-memory tree, no terminal and no file system (M3e, issue 37): the
  * first listing with directories first, opening a directory, going up, the preview, a failed listing, a stale preview, the exit, and
  * the pure path helpers.
  *
  * @author Kevin Lee
  * @since 2026-11-28
  */
object FilesSimulationSpec extends Properties {

  private val env: AppEnv = AppEnv(Capabilities.conservative, ScreenMode.AlternateScreen, Size(NonNegInt(60), NonNegInt(12)))

  private def dir(name: String): Entry = Entry(name, EntryKind.Directory, 0L)

  private def file(name: String, size: Long): Entry = Entry(name, EntryKind.File, size)

  /** `/ghost` is an entry of `/` with no listing of its own, so opening it fails. */
  private val tree: Map[String, Vector[Entry]] = Map(
    "/"               -> Vector(dir("home"), file("a.txt", 12L), dir("bin"), dir("ghost"), Entry("link", EntryKind.Other, 0L)),
    "/home"           -> Vector(file("notes.md", 5L), dir("kevin"), dir("adam")),
    "/home/adam"      -> Vector.empty[Entry],
    "/home/kevin"     -> Vector(dir("src")),
    "/home/kevin/src" -> Vector(file("main.scala", 1L)),
    "/bin"            -> Vector(file("sh", 100L)),
  )

  private val listing: Files.Listing = path => tree.get(path).toRight(s"no such directory: $path")

  private val app = Files.app("/", listing)

  /** The trace after the first listing: one zero advance lets the init task's result and the preview land. */
  private def run(events: Event*): Vector[Simulator.Snapshot[Files.State]] =
    Simulator.run(
      app,
      env,
      Simulator.Step.advance(Duration.Zero) +: events.toVector.map(event => Simulator.Step.events(event)),
      ManualScheduler.of(0.millis),
    )

  private def key(code: KeyCode): Event = Event.key(KeyEvent.press(code))

  private def last(snapshots: Vector[Simulator.Snapshot[Files.State]])(check: Simulator.Snapshot[Files.State] => Result): Result =
    snapshots.lastOption.fold(Result.failure.log("no snapshot"))(check)

  private def names(state: Files.State): Vector[String] = state.entries.map(_.name)

  override def tests: List[Test] = List(
    example(
      "the root is listed with directories first and the first directory previewed",
      last(run())(s =>
        Result.all(
          List(
            Assertions.eqv(s.model.cwd, "/"),
            Assertions.eqv(names(s.model), Vector("bin", "ghost", "home", "a.txt", "link")),
            Assertions.eqv(s.model.preview, Vector("sh")),
          )
        )
      ),
    ),
    example(
      "moving down previews the next directory's children, directories first",
      last(run(key(KeyCode.Down), key(KeyCode.Down)))(s => Assertions.eqv(s.model.preview, Vector("adam/", "kevin/", "notes.md"))),
    ),
    example(
      "a file previews its size",
      last(run(key(KeyCode.Down), key(KeyCode.Down), key(KeyCode.Down)))(s => Assertions.eqv(s.model.preview, Vector("file, 12 bytes"))),
    ),
    example(
      "Enter opens a directory",
      last(run(key(KeyCode.Down), key(KeyCode.Down), key(KeyCode.Enter)))(s =>
        Result.all(List(Assertions.eqv(s.model.cwd, "/home"), Assertions.eqv(names(s.model), Vector("adam", "kevin", "notes.md"))))
      ),
    ),
    example(
      "Backspace goes to the parent",
      last(run(key(KeyCode.Down), key(KeyCode.Down), key(KeyCode.Enter), key(KeyCode.Backspace)))(s => Assertions.eqv(s.model.cwd, "/")),
    ),
    example(
      "a failed listing keeps the directory and shows the error in the footer",
      last(run(key(KeyCode.Down), key(KeyCode.Enter)))(s =>
        Result.all(
          List(
            Assertions.eqv(s.model.cwd, "/"),
            Assertions.eqv(s.model.error, "no such directory: /ghost".some),
            Result
              .assert(Buffer.renderRows(s.frame.buffer).lastOption.exists(_.contains("no such directory: /ghost")))
              .log("footer"),
          )
        )
      ),
    ),
    example(
      "a stale preview is dropped",
      last(run())(s => Assertions.eqv(app.update(s.model, Files.Msg.Previewed("/home", Right(Vector(dir("x")))))._1.preview, Vector("sh"))),
    ),
    example("q exits", last(run(Event.key(KeyEvent.press(KeyCode.Char('q')))))(s => Assertions.eqv(s.model.exit, "quit".some))),
    example(
      "Control-C exits",
      last(run(Event.key(KeyEvent.pressWith(KeyCode.Char('c'), KeyModifiers(KeyModifier.Control)))))(s =>
        Assertions.eqv(s.model.exit, "interrupted".some)
      ),
    ),
    example(
      "an entry that is neither a file nor a directory previews as other",
      last(run(key(KeyCode.End)))(s => Assertions.eqv(s.model.preview, Vector("other"))),
    ),
    example(
      "l and Right open a directory, h and Left go up",
      Result.all(
        List(
          last(run(key(KeyCode.Char('l'))))(s => Assertions.eqv(s.model.cwd, "/bin")),
          last(run(key(KeyCode.Right)))(s => Assertions.eqv(s.model.cwd, "/bin")),
          last(run(key(KeyCode.Right), key(KeyCode.Char('h'))))(s => Assertions.eqv(s.model.cwd, "/")),
          last(run(key(KeyCode.Right), key(KeyCode.Left)))(s => Assertions.eqv(s.model.cwd, "/")),
        )
      ),
    ),
    example(
      "Enter on a file does nothing",
      last(run(key(KeyCode.Down), key(KeyCode.Down), key(KeyCode.Down), key(KeyCode.Enter)))(s => Assertions.eqv(s.model.cwd, "/")),
    ),
    example("Backspace at the root stays at the root", last(run(key(KeyCode.Backspace)))(s => Assertions.eqv(s.model.cwd, "/"))),
    example(
      "r reloads the directory and clears an error",
      last(run(key(KeyCode.Down), key(KeyCode.Enter), key(KeyCode.Char('r'))))(s =>
        Result.all(List(Assertions.eqv(s.model.cwd, "/"), Assertions.eqv(s.model.error, none[String])))
      ),
    ),
    example(
      "a failed preview shows its message",
      last(run())(s => Assertions.eqv(app.update(s.model, Files.Msg.Previewed("/bin", Left("boom")))._1.preview, Vector("boom"))),
    ),
    example(
      "the header shows the directory",
      last(run())(s => Assertions.eqv(Buffer.renderRows(s.frame.buffer).headOption.map(_.trim), "stui files - /".some)),
    ),
    example("normalize drops empty and dot segments and resolves ..", Assertions.eqv(Files.normalize("/a//b/./c/../d"), "/a/b/d")),
    example("normalize never goes above the root", Assertions.eqv(Files.normalize("/../.."), "/")),
    example("normalize turns empty into the root", Assertions.eqv(Files.normalize(""), "/")),
    example("the root has no parent", Assertions.eqv(Files.parentOf("/"), none[String])),
    example("parentOf drops the last segment", Assertions.eqv(Files.parentOf("/a/b"), "/a".some)),
    example("childOf joins under the root", Assertions.eqv(Files.childOf("/", "x"), "/x")),
    example("childOf joins under a directory", Assertions.eqv(Files.childOf("/a", "x"), "/a/x")),
    example("resolve joins a relative path and normalises it", Assertions.eqv(Files.resolve("/a", "b/../c"), "/a/c")),
    example("resolve keeps an absolute path", Assertions.eqv(Files.resolve("/a", "/z"), "/z")),
    example(
      "End then Up selects the same entry in one batch as in two",
      Result.all(
        List(
          last(
            Simulator.run(
              app,
              env,
              Vector(Simulator.Step.advance(Duration.Zero), Simulator.Step.events(key(KeyCode.End), key(KeyCode.Up))),
              ManualScheduler.of(0.millis),
            )
          )(s => Assertions.eqv((s.model.list.selected, s.model.preview), (NonNegInt(3).some, Vector("file, 12 bytes")))),
          last(run(key(KeyCode.End), key(KeyCode.Up)))(s =>
            Assertions.eqv((s.model.list.selected, s.model.preview), (NonNegInt(3).some, Vector("file, 12 bytes")))
          ),
        )
      ),
    ),
    example(
      "going up selects the directory we came from",
      last(run(key(KeyCode.Down), key(KeyCode.Down), key(KeyCode.Enter), key(KeyCode.Backspace)))(s =>
        Result.all(
          List(Assertions.eqv(s.model.cwd, "/"), Assertions.eqv(Files.selected(s.model).map(_.name), "home".some))
        )
      ),
    ),
    example(
      "a failed listing keeps the entries it had",
      last(run(key(KeyCode.Down), key(KeyCode.Enter)))(s => Assertions.eqv(names(s.model), Vector("bin", "ghost", "home", "a.txt", "link"))),
    ),
    example(
      "Ctrl+L and a release do nothing",
      last(
        run(
          Event.key(KeyEvent.pressWith(KeyCode.Char('l'), KeyModifiers(KeyModifier.Control))),
          Event.key(KeyEvent.of(KeyCode.Char('l'), KeyModifiers.empty, KeyEventKind.Release)),
        )
      )(s => Assertions.eqv(s.model.cwd, "/")),
    ),
    example(
      "two Backspaces in one batch select the directory left, as in two batches",
      Result.all(
        List(
          last(
            Simulator.run(
              app,
              env,
              Vector(
                Simulator.Step.advance(Duration.Zero),
                Simulator.Step.events(key(KeyCode.Down), key(KeyCode.Down), key(KeyCode.Enter)),
                Simulator.Step.events(key(KeyCode.Backspace), key(KeyCode.Backspace)),
              ),
              ManualScheduler.of(0.millis),
            )
          )(s => Assertions.eqv((s.model.cwd, Files.selected(s.model).map(_.name)), ("/", "home".some))),
          last(run(key(KeyCode.Down), key(KeyCode.Down), key(KeyCode.Enter), key(KeyCode.Backspace), key(KeyCode.Backspace)))(s =>
            Assertions.eqv((s.model.cwd, Files.selected(s.model).map(_.name)), ("/", "home".some))
          ),
        )
      ),
    ),
    example(
      "r keeps the selected entry",
      last(run(key(KeyCode.Down), key(KeyCode.Char('r'))))(s => Assertions.eqv(Files.selected(s.model).map(_.name), "ghost".some)),
    ),
    example(
      "Alt+Q does not quit and Ctrl+Shift+C does",
      Result.all(
        List(
          last(run(Event.key(KeyEvent.pressWith(KeyCode.Char('q'), KeyModifiers(KeyModifier.Alt)))))(s =>
            Assertions.eqv(s.model.exit, none[String])
          ),
          last(run(Event.key(KeyEvent.pressWith(KeyCode.Char('C'), KeyModifiers(KeyModifier.Shift, KeyModifier.Control)))))(s =>
            Assertions.eqv(s.model.exit, "interrupted".some)
          ),
        )
      ),
    ),
    example(
      "from two levels down, two Backspaces in one batch go up two levels, as in two batches", {
        val down                                          = Vector(
          Simulator.Step.advance(Duration.Zero),
          Simulator.Step.events(key(KeyCode.Down), key(KeyCode.Down)),
          Simulator.Step.events(key(KeyCode.Enter)),
          Simulator.Step.events(key(KeyCode.Down)),
          Simulator.Step.events(key(KeyCode.Enter)),
          Simulator.Step.events(key(KeyCode.Enter)),
        )
        def ending(steps: Vector[Simulator.Step]): Result =
          last(Simulator.run(app, env, down ++ steps, ManualScheduler.of(0.millis)))(s =>
            Assertions.eqv((s.model.cwd, Files.selected(s.model).map(_.name)), ("/home", "kevin".some))
          )
        Result.all(
          List(
            ending(Vector(Simulator.Step.events(key(KeyCode.Backspace), key(KeyCode.Backspace)))),
            ending(Vector(Simulator.Step.events(key(KeyCode.Backspace)), Simulator.Step.events(key(KeyCode.Backspace)))),
          )
        )
      },
    ),
    example(
      "Enter then Backspace in one batch ends where they end in two batches", {
        val down = Vector(Simulator.Step.advance(Duration.Zero), Simulator.Step.events(key(KeyCode.Down), key(KeyCode.Down)))
        def ending(steps: Vector[Simulator.Step]): Result =
          last(Simulator.run(app, env, down ++ steps, ManualScheduler.of(0.millis)))(s =>
            Assertions.eqv((s.model.cwd, Files.selected(s.model).map(_.name)), ("/", "home".some))
          )
        Result.all(
          List(
            ending(Vector(Simulator.Step.events(key(KeyCode.Enter), key(KeyCode.Backspace)))),
            ending(Vector(Simulator.Step.events(key(KeyCode.Enter)), Simulator.Step.events(key(KeyCode.Backspace)))),
          )
        )
      },
    ),
    example(
      "an exception with no message is named by its class",
      Assertions.eqv(Files.messageOf(new RuntimeException()), "java.lang.RuntimeException"),
    ),
    example(
      "a released Ctrl+C does not quit",
      last(run(Event.key(KeyEvent.of(KeyCode.Char('c'), KeyModifiers(KeyModifier.Control), KeyEventKind.Release))))(s =>
        Assertions.eqv(s.model.exit, none[String])
      ),
    ),
    property(
      "the final directory, selection, preview, and error do not depend on how keys fall into batches, from startup on",
      for {
        keys  <- Gen
                   .element1(
                     key(KeyCode.Up),
                     key(KeyCode.Down),
                     key(KeyCode.Home),
                     key(KeyCode.End),
                     key(KeyCode.Enter),
                     key(KeyCode.Backspace),
                     key(KeyCode.Char('r')),
                   )
                   .list(Range.linear(0, 30))
                   .forAll
        sizes <- Gen.int(Range.linear(1, 6)).list(Range.linear(1, 30)).forAll
      } yield {
        /* the keys split into consecutive batches of the generated sizes, the rest as one last batch */
        def batches(all: List[Event], sizes: List[Int]): List[Vector[Event]]                                      = {
          val starts = sizes.scanLeft(0)(_ + _).takeWhile(_ < all.length).toVector
          starts.zip(starts.drop(1) :+ all.length).map { case (from, until) => all.slice(from, until).toVector }.toList
        }
        /* the first batch goes in before the first listing lands, so the keys typed at startup are part of the property */
        def ending(groups: List[Vector[Event]]): Option[(String, Option[String], Vector[String], Option[String])] = {
          val steps = groups match {
            case first :: rest =>
              Simulator.Step.events(first*) +: Simulator.Step.advance(Duration.Zero) +: rest.toVector.map(g => Simulator.Step.events(g*))
            case Nil => Vector(Simulator.Step.advance(Duration.Zero))
          }
          Simulator
            .run(app, env, steps, ManualScheduler.of(0.millis))
            .lastOption
            .map(s => (s.model.cwd, Files.selected(s.model).map(_.name), s.model.preview, s.model.error))
        }
        Assertions.eqv(ending(batches(keys, sizes)), ending(keys.map(Vector(_))))
      },
    ),
    example(
      "Backspace + Enter, Enter + Down, and Enter + End in one batch end as in separate batches", {
        val start = Vector(Simulator.Step.advance(Duration.Zero), Simulator.Step.events(key(KeyCode.Down), key(KeyCode.Down)))
        def ending(steps: Vector[Simulator.Step]): Option[(String, Option[String])] =
          Simulator
            .run(app, env, start ++ steps, ManualScheduler.of(0.millis))
            .lastOption
            .map(s => (s.model.cwd, Files.selected(s.model).map(_.name)))
        def same(first: KeyCode, second: KeyCode): Result                           =
          Assertions.eqv(
            ending(Vector(Simulator.Step.events(key(first), key(second)))),
            ending(Vector(Simulator.Step.events(key(first)), Simulator.Step.events(key(second)))),
          )
        Result.all(
          List(
            same(KeyCode.Enter, KeyCode.Down),
            same(KeyCode.Enter, KeyCode.End),
            last(run(key(KeyCode.Down), key(KeyCode.Down), key(KeyCode.Enter), key(KeyCode.Down), key(KeyCode.Enter)))(s =>
              Assertions.eqv(s.model.cwd, "/home/kevin")
            ),
            Assertions.eqv(
              ending(Vector(Simulator.Step.events(key(KeyCode.Enter)), Simulator.Step.events(key(KeyCode.Backspace), key(KeyCode.Enter)))),
              ending(
                Vector(
                  Simulator.Step.events(key(KeyCode.Enter)),
                  Simulator.Step.events(key(KeyCode.Backspace)),
                  Simulator.Step.events(key(KeyCode.Enter)),
                )
              ),
            ),
          )
        )
      },
    ),
    example(
      "a listing for a directory no longer asked for is dropped",
      last(run())(s => Assertions.eqv(app.update(s.model, Files.Msg.Listed("/bin", Right(Vector(dir("x")))))._1, s.model)),
    ),
    example(
      "keys typed before the first listing lands wait for it (decision C8)",
      /* the sorted root is bin, ghost, home, a.txt, link, so Down, Down, Enter opens home */
      Simulator
        .run(
          app,
          env,
          Vector(
            Simulator.Step.events(key(KeyCode.Down), key(KeyCode.Down), key(KeyCode.Enter)),
            Simulator.Step.advance(Duration.Zero),
          ),
          ManualScheduler.of(0.millis),
        )
        .lastOption
        .fold(Result.failure.log("no snapshot"))(s => Assertions.eqv(s.model.cwd, "/home")),
    ),
    example(
      "keys after r wait for the reload, so a changed directory gives the same result in one batch as in separate batches", {
        /* the root loses bin after its first listing, the change a reload is for */
        def changing: Files.Listing                                                                 = {
          val calls = new java.util.concurrent.atomic.AtomicInteger(0)
          path =>
            if (path === "/" && calls.getAndIncrement() > 0) listing(path).map(_.filter(_.name =!= "bin"))
            else listing(path)
        }
        def ending(steps: Vector[Simulator.Step]): Option[(String, Option[String], Vector[String])] =
          Simulator
            .run(Files.app("/", changing), env, Simulator.Step.advance(Duration.Zero) +: steps, ManualScheduler.of(0.millis))
            .lastOption
            .map(s => (s.model.cwd, Files.selected(s.model).map(_.name), s.model.preview))
        Result.all(
          List(
            Assertions.eqv(
              ending(Vector(Simulator.Step.events(key(KeyCode.Char('r')), key(KeyCode.Down)))),
              ending(Vector(Simulator.Step.events(key(KeyCode.Char('r'))), Simulator.Step.events(key(KeyCode.Down)))),
            ),
            Assertions.eqv(
              ending(Vector(Simulator.Step.events(key(KeyCode.Char('r')), key(KeyCode.Enter)))),
              ending(Vector(Simulator.Step.events(key(KeyCode.Char('r'))), Simulator.Step.events(key(KeyCode.Enter)))),
            ),
          )
        )
      },
    ),
    example(
      "three Enters in one batch open three levels, each waiting for the listing before it", {
        val deep: Files.Listing = path =>
          Map(
            "/"      -> Vector(dir("a")),
            "/a"     -> Vector(dir("b")),
            "/a/b"   -> Vector(dir("c")),
            "/a/b/c" -> Vector.empty[Entry],
          ).get(path).toRight(s"no such directory: $path")
        Simulator
          .run(
            Files.app("/", deep),
            env,
            Vector(
              Simulator.Step.advance(Duration.Zero),
              Simulator.Step.events(key(KeyCode.Enter), key(KeyCode.Enter), key(KeyCode.Enter)),
            ),
            ManualScheduler.of(0.millis),
          )
          .lastOption
          .fold(Result.failure.log("no snapshot"))(s => Assertions.eqv(s.model.cwd, "/a/b/c"))
      },
    ),
    example(
      "a key queued behind a failed listing is replayed after the failure",
      /* Down selects ghost, Enter asks for the missing /ghost, and the Down behind it moves to home once the listing fails */
      Simulator
        .run(
          app,
          env,
          Vector(
            Simulator.Step.advance(Duration.Zero),
            Simulator.Step.events(key(KeyCode.Down), key(KeyCode.Enter), key(KeyCode.Down)),
          ),
          ManualScheduler.of(0.millis),
        )
        .lastOption
        .fold(Result.failure.log("no snapshot")) { s =>
          Result.all(
            List(
              Assertions.eqv(s.model.cwd, "/"),
              Assertions.eqv(s.model.error, "no such directory: /ghost".some),
              Assertions.eqv(Files.selected(s.model).map(_.name), "home".some),
            )
          )
        },
    ),
    example(
      "the queue keeps 256 keys and drops the newest beyond that", {
        def ending(downs: Int): Option[String] =
          Simulator
            .run(
              app,
              env,
              Vector(
                Simulator.Step.advance(Duration.Zero),
                Simulator.Step.events(key(KeyCode.Down), key(KeyCode.Down)),
                Simulator.Step.events((key(KeyCode.Enter) +: Vector.fill(downs)(key(KeyCode.Down)) :+ key(KeyCode.Backspace))*),
              ),
              ManualScheduler.of(0.millis),
            )
            .lastOption
            .map(_.model.cwd)
        /* Enter on home starts a listing, so the Downs and the Backspace queue: 255 + 1 fit, with 256 Downs the Backspace is dropped */
        Result.all(List(Assertions.eqv(ending(255), "/".some), Assertions.eqv(ending(256), "/home".some)))
      },
    ),
  )

}
