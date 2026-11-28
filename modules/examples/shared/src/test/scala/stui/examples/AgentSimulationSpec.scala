package stui.examples

import cats.syntax.all.*
import hedgehog.*
import hedgehog.runner.*
import refined4s.types.numeric.{NonNegInt, PosInt}
import stui.app.{AppEnv, Cmd, Simulator, SubKey}
import stui.core.buffer.Buffer
import stui.core.capability.Capabilities
import stui.core.event.{Event, KeyCode, KeyEvent, KeyEventKind, KeyModifier, KeyModifiers}
import stui.core.geometry.{Position, Size}
import stui.core.style.Modifier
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
      "five ticks stream all five lines into the live pane",
      last(run((send ++ Vector.fill(5)(tick))*))(s =>
        Result.all(
          List(
            Assertions.eqv(s.model.live.lines.map(_.spans.map(_.content).mkString), Agent.script("hi")),
            Assertions.eqv(s.prints.length, 0),
            /* the live pane has three inner rows and follows its tail, so the newest line is the one on screen */
            Result.assert(Buffer.renderRows(s.frame.buffer).exists(_.contains("done: 2 characters received"))).log("live pane"),
          )
        )
      ),
    ),
    example(
      "the tick after the last line prints the turn, clears the inline live pane, and ends the subscription",
      last(run((send ++ Vector.fill(6)(tick))*))(s =>
        Result.all(
          List(
            Assertions.eqv(s.prints.length, 1),
            Assertions.eqv(s.model.live.lines, Vector.empty[stui.core.text.Line]),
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
    example(
      "on the alternate screen the finished turn stays in the live pane",
      last(
        Simulator.run(
          Agent.app,
          AppEnv(Capabilities.conservative, ScreenMode.AlternateScreen, Size(NonNegInt(60), NonNegInt(12))),
          send ++ Vector.fill(6)(tick),
          ManualScheduler.of(0.millis),
        )
      )(s =>
        Result.all(
          List(
            Assertions.eqv(s.model.live.lines.map(_.spans.map(_.content).mkString), Agent.script("hi")),
            Assertions.eqv(s.model.run, none[Agent.Run]),
          )
        )
      ),
    ),
    example(
      "a release is ignored",
      last(run(events(Event.key(KeyEvent.of(KeyCode.Char('h'), KeyModifiers.empty, KeyEventKind.Release)))))(s =>
        Assertions.eqv(s.model.prompt.value, "")
      ),
    ),
    example(
      "a prompt longer than the field is stored scrolled, so the caret stays in view",
      last(run(events((1 to 70).map(_ => char('x'))*)))(s =>
        Result.all(
          List(
            Result.assert(s.model.prompt.scroll.value > 0).log(s"scroll ${s.model.prompt.scroll.value.toString}"),
            Result.assert(s.frame.cursor.exists(p => p.x.value <= 58)).log(s"cursor ${s.frame.cursor.show}"),
          )
        )
      ),
    ),
    example(
      "Ctrl+Shift+C quits, and Ctrl+Shift+D quits on an empty prompt",
      Result.all(
        List(
          last(run(events(Event.key(KeyEvent.pressWith(KeyCode.Char('C'), KeyModifiers(KeyModifier.Shift, KeyModifier.Control))))))(s =>
            Assertions.eqv(s.model.exit, "interrupted".some)
          ),
          last(run(events(Event.key(KeyEvent.pressWith(KeyCode.Char('D'), KeyModifiers(KeyModifier.Shift, KeyModifier.Control))))))(s =>
            Assertions.eqv(s.model.exit, "end of input".some)
          ),
        )
      ),
    ),
    example(
      "Alt+Enter and a released Enter do not submit",
      Result.all(
        List(
          last(run(events(char('h')), events(Event.key(KeyEvent.pressWith(KeyCode.Enter, KeyModifiers(KeyModifier.Alt))))))(s =>
            Assertions.eqv(s.model.run, none[Agent.Run])
          ),
          last(run(events(char('h')), events(Event.key(KeyEvent.of(KeyCode.Enter, KeyModifiers.empty, KeyEventKind.Release)))))(s =>
            Assertions.eqv(s.model.run, none[Agent.Run])
          ),
        )
      ),
    ),
    example(
      "Enter after the last line prints the finished turn and starts the next run",
      last(run((send ++ Vector.fill(5)(tick) ++ Vector(events(char('y'), char('o')), events(key(KeyCode.Enter))))*))(s =>
        Result.all(
          List(
            Assertions.eqv(s.prints.length, 1),
            Assertions.eqv(s.model.turns, 1),
            Assertions.eqv(s.model.run.flatMap(_.lines.headOption), "> yo".some),
          )
        )
      ),
    ),
    example(
      "a tick with no run changes nothing",
      last(run())(s =>
        Agent.app.update(s.model, Agent.Msg.Tick(1.second)) match {
          case (model, Cmd.None) => Assertions.eqv(model, s.model)
          case _ => Result.failure.log("a stale tick issued a command")
        }
      ),
    ),
    example(
      "the printed turn header is bold",
      last(run((send ++ Vector.fill(6)(tick))*))(s =>
        Result
          .assert(
            s.prints.headOption.flatMap(_.cell(Position(NonNegInt(0), NonNegInt(0)))).exists(_.style.modifiers.contains(Modifier.Bold))
          )
          .log("the turn header is not bold")
      ),
    ),
    example(
      "Enter after four lines does not finish the run",
      last(run((send ++ Vector.fill(4)(tick) ++ Vector(events(char('y'), char('o')), events(key(KeyCode.Enter))))*))(s =>
        Result.all(
          List(
            Assertions.eqv(s.prints.length, 0),
            Assertions.eqv(s.model.run.map(_.emitted), 4.some),
            Assertions.eqv(s.model.prompt.value, "yo"),
          )
        )
      ),
    ),
    example(
      "c, C, and d typed into the prompt are text, and a released Ctrl+C does not quit",
      last(
        run(
          events(char('d')),
          events(char('c')),
          events(Event.key(KeyEvent.pressWith(KeyCode.Char('C'), KeyModifiers(KeyModifier.Shift)))),
          events(Event.key(KeyEvent.of(KeyCode.Char('c'), KeyModifiers(KeyModifier.Control), KeyEventKind.Release))),
        )
      )(s => Result.all(List(Assertions.eqv(s.model.exit, none[String]), Assertions.eqv(s.model.prompt.value, "dcC")))),
    ),
  )

}
