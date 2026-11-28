package stui.examples

import cats.syntax.all.*
import hedgehog.*
import hedgehog.runner.*
import refined4s.types.numeric.NonNegInt
import stui.app.{AppEnv, Simulator}
import stui.core.buffer.Buffer
import stui.core.capability.Capabilities
import stui.core.event.{Event, KeyCode, KeyEvent, KeyEventKind, KeyModifier, KeyModifiers}
import stui.core.geometry.{Position, Size}
import stui.core.spi.ScreenMode
import stui.testkit.{Assertions, ManualScheduler, Rendering}
import stui.widgets.TextInputState.*

import scala.concurrent.duration.*

/** The todo list tested through the public simulator alone, no terminal (M3e, issue 37): adding with surrogate halves and Hangul, the
  * caret two columns after a syllable, `q` as text while adding, cancel, rename, toggle, delete, Control-C in every mode, and the
  * returned-model fixed point as a property.
  *
  * @author Kevin Lee
  * @since 2026-11-28
  */
object TodoSimulationSpec extends Properties {

  private val size: Size = Size(NonNegInt(40), NonNegInt(12))

  private val env: AppEnv = AppEnv(Capabilities.conservative, ScreenMode.AlternateScreen, size)

  private def run(events: Event*): Vector[Simulator.Snapshot[Todo.State]] =
    Simulator.runEvents(Todo.app, env, events.toVector, ManualScheduler.of(0.millis))

  private def key(code: KeyCode): Event = Event.key(KeyEvent.press(code))

  private def char(c: Char): Event = key(KeyCode.Char(c))

  private def ctrl(c: Char): Event = Event.key(KeyEvent.pressWith(KeyCode.Char(c), KeyModifiers(KeyModifier.Control)))

  private def last(snapshots: Vector[Simulator.Snapshot[Todo.State]])(check: Simulator.Snapshot[Todo.State] => Result): Result =
    snapshots.lastOption.fold(Result.failure.log("no snapshot"))(check)

  private val memo: String = new String(Character.toChars(0x1f4dd))

  private def titles(state: Todo.State): Vector[String] = state.items.map(_.title)

  /** Keys that drive every mode: browse keys, mode switches, text, editing keys, and Enter / Escape. */
  private val todoKey: Gen[Event] = Gen.element1(
    key(KeyCode.Up),
    key(KeyCode.Down),
    key(KeyCode.Home),
    key(KeyCode.End),
    char(' '),
    char('a'),
    char('e'),
    char('d'),
    char('x'),
    char('한'),
    key(KeyCode.Backspace),
    key(KeyCode.Left),
    key(KeyCode.Enter),
    key(KeyCode.Escape),
  )

  override def tests: List[Test] = List(
    example(
      "adding a title with an emoji and Hangul appends and selects it",
      last(run(char('a'), char(memo.charAt(0)), char(memo.charAt(1)), char('한'), key(KeyCode.Enter)))(s =>
        Result.all(
          List(
            Assertions.eqv(titles(s.model).lastOption, s"${memo}한".some),
            Assertions.eqv(s.model.list.selected, NonNegInt(3).some),
            Assertions.eqv(s.model.mode, Todo.Mode.Browse),
          )
        )
      ),
    ),
    example(
      "the caret after a typed syllable sits two columns along the field",
      last(run(char('a'), char('한')))(s => Assertions.eqv(s.frame.cursor, Position(NonNegInt(3), NonNegInt(9)).some)),
    ),
    example(
      "q while adding is text, not an exit",
      last(run(char('a'), char('q')))(s => Result.all(List(Result.assert(!s.exit).log("exited"), Assertions.eqv(s.model.input.value, "q")))),
    ),
    example(
      "Escape discards the new title",
      last(run(char('a'), char('x'), key(KeyCode.Escape)))(s =>
        Result.all(List(Assertions.eqv(s.model.items.length, 3), Assertions.eqv(s.model.mode, Todo.Mode.Browse)))
      ),
    ),
    example(
      "e, Control-U, a new title, and Enter rename the selected item",
      last(run(char('e'), ctrl('u'), char('x'), key(KeyCode.Enter)))(s => Assertions.eqv(titles(s.model).headOption, "x".some)),
    ),
    example(
      "Space toggles the selected item",
      last(run(char(' ')))(s => Assertions.eqv(s.model.items.headOption.map(_.done), false.some)),
    ),
    example(
      "d deletes the selected item",
      last(run(char('d')))(s => Assertions.eqv(titles(s.model), Vector("한국어 할 일 확인", "日本語のメモ 📝"))),
    ),
    example(
      "Control-C exits while adding",
      last(run(char('a'), ctrl('c')))(s =>
        Result.all(List(Result.assert(s.exit).log("exit"), Assertions.eqv(s.model.exit, "interrupted".some)))
      ),
    ),
    example(
      "q exits while browsing",
      last(run(char('q')))(s => Assertions.eqv(s.model.exit, "quit".some)),
    ),
    example(
      "the header counts the items and the done ones",
      last(run())(s => Assertions.eqv(Buffer.renderRows(s.frame.buffer).headOption.map(_.trim), "stui todo - 3 items, 1 done".some)),
    ),
    example(
      "j, k, End, and Home move the selection, End clamped to the last item by update",
      Result.all(
        List(
          last(run(char('j')))(s => Assertions.eqv(s.model.list.selected, NonNegInt(1).some)),
          last(run(char('j'), char('k')))(s => Assertions.eqv(s.model.list.selected, NonNegInt(0).some)),
          last(run(key(KeyCode.End)))(s => Assertions.eqv(s.model.list.selected, NonNegInt(2).some)),
          last(run(key(KeyCode.End), key(KeyCode.Home)))(s => Assertions.eqv(s.model.list.selected, NonNegInt(0).some)),
        )
      ),
    ),
    example(
      "Enter on an empty title adds nothing and returns to browsing",
      last(run(char('a'), char(' '), key(KeyCode.Enter)))(s =>
        Result.all(List(Assertions.eqv(s.model.items.length, 3), Assertions.eqv(s.model.mode, Todo.Mode.Browse)))
      ),
    ),
    example(
      "a paste while adding goes into the title as one line",
      last(run(char('a'), Event.paste("x\ny")))(s => Assertions.eqv(s.model.input.value, "x y")),
    ),
    example(
      "a paste while browsing is ignored",
      last(run(Event.paste("zzz")))(s => Result.all(List(Assertions.eqv(s.model.items.length, 3), Assertions.eqv(s.model.input.value, "")))),
    ),
    example(
      "e and d on an empty list change nothing",
      last(run(char('d'), char('d'), char('d'), char('d'), char('e')))(s =>
        Result.all(List(Assertions.eqv(s.model.items, Vector.empty[Todo.Item]), Assertions.eqv(s.model.mode, Todo.Mode.Browse)))
      ),
    ),
    example(
      "the editing field shows the selected title with the caret after it",
      last(run(char('j'), char('e')))(s =>
        Result.all(
          List(
            Assertions.eqv(s.model.mode, Todo.Mode.Editing(NonNegInt(1))),
            Assertions.eqv(s.model.input.value, "한국어 할 일 확인"),
            /* 한국어 (6) + space + 할 (2) + space + 일 (2) + space + 확인 (4) = 17 columns, inside the 38-column field */
            Assertions.eqv(s.frame.cursor, Position(NonNegInt(18), NonNegInt(9)).some),
          )
        )
      ),
    ),
    property(
      "the returned model is a fixed point",
      todoKey.list(Range.linear(0, 16)).forAll.map { keys =>
        Result.all(
          run(keys*).toList.map { s =>
            val (_, again) = Rendering.stateful(Todo.app.view(s.model).root, size, s.model)
            Assertions.eqv(again, s.model)
          }
        )
      },
    ),
    example(
      "Ctrl+D, Ctrl+A, and Alt+Q do nothing while browsing",
      last(
        run(
          ctrl('d'),
          ctrl('a'),
          Event.key(KeyEvent.pressWith(KeyCode.Char('q'), KeyModifiers(KeyModifier.Alt))),
        )
      )(s =>
        Result.all(
          List(
            Assertions.eqv(s.model.items.length, 3),
            Assertions.eqv(s.model.mode, Todo.Mode.Browse),
            Assertions.eqv(s.model.exit, none[String]),
          )
        )
      ),
    ),
    example(
      "a release is ignored",
      last(run(Event.key(KeyEvent.of(KeyCode.Char('d'), KeyModifiers.empty, KeyEventKind.Release))))(s =>
        Assertions.eqv(s.model.items.length, 3)
      ),
    ),
    example(
      "End then Up selects the same item in one batch as in two",
      Result.all(
        List(
          last(
            Simulator.run(Todo.app, env, Vector(Simulator.Step.events(key(KeyCode.End), key(KeyCode.Up))), ManualScheduler.of(0.millis))
          )(s => Assertions.eqv(s.model.list.selected, NonNegInt(1).some)),
          last(run(key(KeyCode.End), key(KeyCode.Up)))(s => Assertions.eqv(s.model.list.selected, NonNegInt(1).some)),
        )
      ),
    ),
    example(
      "a title longer than the field is stored scrolled, so the caret stays in view",
      last(run((char('a') +: (1 to 50).map(_ => char('x')))*))(s =>
        Result.all(
          List(
            Result.assert(s.model.input.scroll.value > 0).log(s"scroll ${s.model.input.scroll.value.toString}"),
            Result.assert(s.frame.cursor.exists(p => p.x.value <= 38)).log(s"cursor ${s.frame.cursor.show}"),
          )
        )
      ),
    ),
    example(
      "Ctrl+Shift+C (the kitty protocol's upper-case C with Shift and Control) quits",
      last(run(Event.key(KeyEvent.pressWith(KeyCode.Char('C'), KeyModifiers(KeyModifier.Shift, KeyModifier.Control)))))(s =>
        Assertions.eqv(s.model.exit, "interrupted".some)
      ),
    ),
    example(
      "Ctrl+Enter does not save a title",
      last(run(char('a'), char('x'), Event.key(KeyEvent.pressWith(KeyCode.Enter, KeyModifiers(KeyModifier.Control)))))(s =>
        Result.all(List(Assertions.eqv(s.model.items.length, 3), Assertions.eqv(s.model.mode, Todo.Mode.Adding)))
      ),
    ),
    example(
      "End, d, and Up select the same item in one batch as in three",
      Result.all(
        List(
          last(
            Simulator
              .run(Todo.app, env, Vector(Simulator.Step.events(key(KeyCode.End), char('d'), key(KeyCode.Up))), ManualScheduler.of(0.millis))
          )(s => Assertions.eqv((s.model.items.length, s.model.list.selected), (2, NonNegInt(0).some))),
          last(run(key(KeyCode.End), char('d'), key(KeyCode.Up)))(s =>
            Assertions.eqv((s.model.items.length, s.model.list.selected), (2, NonNegInt(0).some))
          ),
        )
      ),
    ),
    example(
      "Alt+Escape does not cancel a title",
      last(run(char('a'), char('x'), Event.key(KeyEvent.pressWith(KeyCode.Escape, KeyModifiers(KeyModifier.Alt)))))(s =>
        Result.all(List(Assertions.eqv(s.model.mode, Todo.Mode.Adding), Assertions.eqv(s.model.input.value, "x")))
      ),
    ),
    example(
      "c and C typed into a title are text, not Ctrl+C",
      last(run(char('a'), char('c'), Event.key(KeyEvent.pressWith(KeyCode.Char('C'), KeyModifiers(KeyModifier.Shift)))))(s =>
        Result.all(List(Assertions.eqv(s.model.exit, none[String]), Assertions.eqv(s.model.input.value, "cC")))
      ),
    ),
    example(
      "Hyper+D and a released Ctrl+C do nothing while browsing",
      last(
        run(
          Event.key(KeyEvent.pressWith(KeyCode.Char('d'), KeyModifiers(KeyModifier.Hyper))),
          Event.key(KeyEvent.of(KeyCode.Char('c'), KeyModifiers(KeyModifier.Control), KeyEventKind.Release)),
        )
      )(s => Result.all(List(Assertions.eqv(s.model.items.length, 3), Assertions.eqv(s.model.exit, none[String])))),
    ),
  )

}
