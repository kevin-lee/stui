package stui.examples

import cats.syntax.all.*
import hedgehog.*
import hedgehog.runner.*
import refined4s.types.numeric.{NonNegInt, PosInt}
import stui.app.{AppEnv, Simulator, SubKey}
import stui.core.buffer.Buffer
import stui.core.capability.Capabilities
import stui.core.event.{Event, KeyCode, KeyEvent, KeyModifier, KeyModifiers}
import stui.core.geometry.Size
import stui.core.spi.ScreenMode
import stui.testkit.{Assertions, ManualScheduler}
import stui.widgets.TextInputState.*

import scala.concurrent.duration.*

/** The inline agent harness tested through the public simulator alone, no terminal (M3e, issue 37): Enter starts a run and its tick
  * subscription, the ticks stream the script into the live pane, the last tick prints the turn above the UI and ends the
  * subscription, Enter during a run is ignored, and Control-D quits only on an empty prompt.
  *
  * @author Kevin Lee
  * @since 2026-11-28
  */
object AgentSimulationSpec extends Properties {

  private val env: AppEnv = AppEnv(Capabilities.conservative, ScreenMode.inlineOf(PosInt(10)), Size(NonNegInt(60), NonNegInt(10)))

  private def run(steps: Simulator.Step*): Vector[Simulator.Snapshot[Agent.State]] =
    Simulator.run(Agent.app, env, steps.toVector, ManualScheduler.of(0.millis))

  private def key(code: KeyCode): Event = Event.key(KeyEvent.press(code))

  private def char(c: Char): Event = key(KeyCode.Char(c))

  private def ctrl(c: Char): Event = Event.key(KeyEvent.pressWith(KeyCode.Char(c), KeyModifiers(KeyModifier.Control)))

  private def events(events: Event*): Simulator.Step = Simulator.Step.events(events*)

  private val tick: Simulator.Step = Simulator.Step.advance(Agent.interval)

  private def last(snapshots: Vector[Simulator.Snapshot[Agent.State]])(check: Simulator.Snapshot[Agent.State] => Result): Result =
    snapshots.lastOption.fold(Result.failure.log("no snapshot"))(check)

  private val send: Vector[Simulator.Step] = Vector(events(char('h'), char('i')), events(key(KeyCode.Enter)))

  override def tests: List[Test] = List(
    example(
      "Enter starts a run with its tick subscription",
      last(run(send*))(s =>
        Result.all(
          List(
            Assertions.eqv(s.subscriptions, Set[SubKey](SubKey.Every(Agent.interval))),
            Assertions.eqv(s.model.prompt.value, ""),
            Assertions.eqv(s.model.run.map(_.lines), Agent.script("hi").some),
          )
        )
      ),
    ),
    example(
      "four ticks stream four lines into the live pane",
      last(run((send ++ Vector.fill(4)(tick))*))(s =>
        Result.all(
          List(
            Assertions.eqv(s.model.live.lines.map(_.spans.map(_.content).mkString), Agent.script("hi").take(4)),
            /* the live pane has three inner rows and follows its tail, so the newest line is the one on screen */
            Result.assert(Buffer.renderRows(s.frame.buffer).exists(_.contains("output checked"))).log("live pane"),
          )
        )
      ),
    ),
    example(
      "the fifth tick prints the turn above the UI and ends the subscription",
      last(run((send ++ Vector.fill(5)(tick))*))(s =>
        Result.all(
          List(
            Assertions.eqv(s.prints.length, 1),
            Assertions.eqv(
              s.prints.headOption.map(print => Buffer.renderRows(print).take(2).map(_.trim)),
              Vector("turn 1", "> hi").some,
            ),
            Assertions.eqv(s.subscriptions, Set.empty[SubKey]),
            Assertions.eqv(s.model.turns, 1),
          )
        )
      ),
    ),
    example(
      "Enter during a run is ignored",
      last(run((send ++ Vector(tick, events(char('x')), events(key(KeyCode.Enter))))*))(s =>
        Result.all(
          List(
            Assertions.eqv(s.model.prompt.value, "x"),
            Assertions.eqv(s.model.run.flatMap(_.lines.headOption), "> hi".some),
          )
        )
      ),
    ),
    example(
      "Control-D with text does not exit",
      last(run(events(char('h')), events(ctrl('d'))))(s => Result.assert(!s.exit).log("exited")),
    ),
    example(
      "Control-D on an empty prompt exits",
      last(run(events(ctrl('d'))))(s => Assertions.eqv(s.model.exit, "end of input".some)),
    ),
    example(
      "Control-C exits with text in the prompt",
      last(run(events(char('h')), events(ctrl('c'))))(s => Assertions.eqv(s.model.exit, "interrupted".some)),
    ),
    example(
      "Enter on a blank prompt starts no run",
      last(run(events(char(' ')), events(key(KeyCode.Enter))))(s =>
        Result.all(List(Assertions.eqv(s.model.run, none[Agent.Run]), Assertions.eqv(s.subscriptions, Set.empty[SubKey])))
      ),
    ),
    example(
      "a paste goes into the prompt as one line",
      last(run(events(Event.paste("a\nb"))))(s => Assertions.eqv(s.model.prompt.value, "a b")),
    ),
    example(
      "the header says when a run is active",
      Result.all(
        List(
          last(run())(s => Assertions.eqv(Buffer.renderRows(s.frame.buffer).headOption.map(_.trim), "stui agent - turn 1".some)),
          last(run(send*))(s =>
            Assertions.eqv(Buffer.renderRows(s.frame.buffer).headOption.map(_.trim), "stui agent - turn 1 (running)".some)
          ),
        )
      ),
    ),
    example(
      "the caret sits after the typed prompt",
      last(run(events(char('한'), char('a'))))(s =>
        /* the prompt field's inner row is the third row from the bottom, its inner x is 1, 한a is three columns */
        Assertions.eqv(s.frame.cursor.map(p => (p.x.value, p.y.value)), (4, 7).some)
      ),
    ),
  )

}
