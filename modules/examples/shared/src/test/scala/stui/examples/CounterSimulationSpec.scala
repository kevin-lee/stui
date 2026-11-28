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
import stui.testkit.{Assertions, ManualScheduler}

import scala.concurrent.duration.*

/** The counter tested through the public simulator alone, no terminal (M3e, issue 37): the first frame, counting, both exits, and the
  * count as the difference of the presses as a property.
  *
  * @author Kevin Lee
  * @since 2026-11-28
  */
object CounterSimulationSpec extends Properties {

  private val env: AppEnv = AppEnv(Capabilities.conservative, ScreenMode.AlternateScreen, Size(NonNegInt(30), NonNegInt(5)))

  private def run(events: Event*): Vector[Simulator.Snapshot[Int]] =
    Simulator.runEvents(Counter.app, env, events.toVector, ManualScheduler.of(0.millis))

  private def key(code: KeyCode): Event = Event.key(KeyEvent.press(code))

  private def char(c: Char): Event = key(KeyCode.Char(c))

  private def last(snapshots: Vector[Simulator.Snapshot[Int]])(check: Simulator.Snapshot[Int] => Result): Result =
    snapshots.lastOption.fold(Result.failure.log("no snapshot"))(check)

  private val counterKey: Gen[Event] = Gen.element1(char('+'), char('-'), key(KeyCode.Up), key(KeyCode.Down), char('x'))

  private def delta(event: Event): Int = event match {
    case Event.Key(KeyEvent(KeyCode.Char('+') | KeyCode.Up, _, _)) => 1
    case Event.Key(KeyEvent(KeyCode.Char('-') | KeyCode.Down, _, _)) => -1
    case _ => 0
  }

  override def tests: List[Test] = List(
    example(
      "the first frame shows the title, the count, and the help",
      last(run())(s =>
        Assertions.eqv(
          Buffer.renderRows(s.frame.buffer).take(3).map(_.trim),
          Vector("stui counter", "count: 0", "+ / - to change, q to quit"),
        )
      ),
    ),
    example(
      "+ + - counts to one",
      last(run(char('+'), char('+'), char('-')))(s =>
        Result.all(List(Assertions.eqv(s.model, 1), Assertions.eqv(Buffer.renderRows(s.frame.buffer).lift(1).map(_.trim), "count: 1".some)))
      ),
    ),
    example("q exits", last(run(char('q')))(s => Result.assert(s.exit).log("exit"))),
    example(
      "Control-C exits",
      last(run(Event.key(KeyEvent.pressWith(KeyCode.Char('c'), KeyModifiers(KeyModifier.Control)))))(s => Result.assert(s.exit).log("exit")),
    ),
    property(
      "the count is the presses up minus the presses down",
      for {
        keys <- counterKey.list(Range.linear(0, 20)).forAll
      } yield last(run(keys*))(s => Assertions.eqv(s.model, keys.map(delta).sum)),
    ),
    example(
      "Ctrl+K and a released + do not count",
      last(
        run(
          Event.key(KeyEvent.pressWith(KeyCode.Char('k'), KeyModifiers(KeyModifier.Control))),
          Event.key(KeyEvent.of(KeyCode.Char('+'), KeyModifiers.empty, KeyEventKind.Release)),
        )
      )(s => Assertions.eqv(s.model, 0)),
    ),
    example(
      "Ctrl+Shift+C quits and Alt+Plus does not count",
      Result.all(
        List(
          last(run(Event.key(KeyEvent.pressWith(KeyCode.Char('C'), KeyModifiers(KeyModifier.Shift, KeyModifier.Control)))))(s =>
            Result.assert(s.exit).log("exit")
          ),
          last(run(Event.key(KeyEvent.pressWith(KeyCode.Char('+'), KeyModifiers(KeyModifier.Alt)))))(s => Assertions.eqv(s.model, 0)),
        )
      ),
    ),
    example(
      "Shift+Up counts, Super, Hyper, and Meta with Up do not, and a released Ctrl+C does not quit",
      last(
        run(
          Event.key(KeyEvent.pressWith(KeyCode.Up, KeyModifiers(KeyModifier.Shift))),
          Event.key(KeyEvent.pressWith(KeyCode.Up, KeyModifiers(KeyModifier.Super))),
          Event.key(KeyEvent.pressWith(KeyCode.Up, KeyModifiers(KeyModifier.Hyper))),
          Event.key(KeyEvent.pressWith(KeyCode.Up, KeyModifiers(KeyModifier.Meta))),
          Event.key(KeyEvent.of(KeyCode.Char('c'), KeyModifiers(KeyModifier.Control), KeyEventKind.Release)),
        )
      )(s => Result.all(List(Assertions.eqv(s.model, 1), Result.assert(!s.exit).log("exited")))),
    ),
  )

}
