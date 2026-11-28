package stui.examples

import cats.{Eq, Hash, Show}
import cats.derived.strict.*
import cats.syntax.all.*
import refined4s.types.numeric.PosInt
import stui.app.{AppEnv, Cmd, StuiApp, Sub, View}
import stui.core.buffer.Canvas
import stui.core.event.{Event, KeyCode, KeyEvent, KeyModifier}
import stui.core.geometry.Rect
import stui.core.layout.{Axis, Constraint, Direction}
import stui.core.style.Style
import stui.core.text.{Line, Text}
import stui.widgets.{Block, BorderSet, LogRing, LogView, LogViewState, TextInput, TextInputState}
import stui.widgets.LogRing.*
import stui.widgets.LogView.*
import stui.widgets.TextInput.*
import stui.widgets.TextInputState.*

import scala.concurrent.duration.*

/** The inline agent-harness demo (M3e, issue 37), the use case design doc section 5 names as a target: a prompt at the bottom, the
  * live turn streaming into a [[LogView]] while a run is active (one line per 150 ms tick of a `Sub.every`, which exists only while a
  * run does), and each finished turn printed above the UI with `Cmd.Print`, so it lands in the terminal's scrollback under inline
  * mode. The "agent" is a script, so the demo is deterministic. Enter sends a non-blank prompt when no run is active, Ctrl+D on an
  * empty prompt quits, Ctrl+C quits, a paste goes into the prompt, and the other keys edit it.
  *
  * @author Kevin Lee
  * @since 2026-11-28
  */
object Agent {

  /** A run: the script lines and how many were streamed so far. */
  final case class Run(lines: Vector[String], emitted: Int) derives Eq, Show, Hash

  /** The model: the environment (for the border glyphs), the prompt, the live pane, the active run, the finished turns, and the exit
    * reason once one was asked for.
    */
  final case class State(
    env: AppEnv,
    prompt: TextInputState,
    live: LogRing,
    liveState: LogViewState,
    run: Option[Run],
    turns: Int,
    exit: Option[String],
  ) derives Eq,
        Show,
        Hash

  /** The messages: an exit request, a key, a paste, and a stream tick. */
  enum Msg derives Eq, Show, Hash {
    case Quit(reason: String)
    case Key(event: KeyEvent)
    case Paste(text: String)
    case Tick(now: FiniteDuration)
  }

  /** The tick interval of a run. */
  val interval: FiniteDuration = 150.millis

  private val LiveBound: PosInt = PosInt(200)

  /** The scripted reply to `prompt`. */
  def script(prompt: String): Vector[String] =
    Vector(
      s"> $prompt",
      "thinking...",
      "reading the workspace (3 files)",
      "한국어 · 日本語 · 🎉 output checked",
      s"done: ${prompt.length.toString} characters received",
    )

  private def hasControl(key: KeyEvent, c: Char): Boolean = key.code === KeyCode.Char(c) && key.modifiers.contains(KeyModifier.Control)

  private def submit(state: State): State = {
    val text = state.prompt.value.trim
    if (text.isEmpty || state.run.isDefined) state
    else
      state.copy(
        prompt = TextInputState.empty,
        live = LogRing.empty(LiveBound),
        liveState = LogViewState.following,
        run = Run(script(text), 0).some,
      )
  }

  private def tick(state: State): (State, Cmd[Msg]) =
    state.run match {
      case Some(run) =>
        val live    = run.lines.lift(run.emitted).fold(state.live)(line => state.live.append(Line.raw(line)))
        val emitted = run.emitted + 1
        if (emitted >= run.lines.length) {
          val turns = state.turns + 1
          (
            state.copy(live = LogRing.empty(LiveBound), run = none[Run], turns = turns),
            Cmd.print(Text.of((Line.styled(s"turn ${turns.toString}", Style.empty.bold) +: run.lines.map(Line.raw))*)),
          )
        } else {
          (state.copy(live = live, run = run.copy(emitted = emitted).some), Cmd.none)
        }
      case None => (state, Cmd.none)
    }

  private def render(area: Rect, canvas: Canvas, state: State): State = {
    val set                           = BorderSet.forCapabilities(state.env.capabilities)
    val (header, live, field, footer) =
      Axis.of(Direction.Vertical).split4(area, Constraint.length(1), Constraint.fill(1), Constraint.length(3), Constraint.length(1))
    val running                       = if (state.run.isDefined) " (running)" else ""
    Line.raw(s"stui agent - turn ${(state.turns + 1).toString}$running").render(header, canvas)
    val liveState                     =
      LogView
        .of(state.live)
        .withBlock(Block.bordered.withBorderSet(set).withTitle(Line.raw(" live ")))
        .render(live, canvas, state.liveState)
    val prompt                        =
      TextInput
        .default
        .withBlock(Block.bordered.withBorderSet(set).withTitle(Line.raw(" prompt ")))
        .withPlaceholder("ask something")
        .render(field, canvas, state.prompt)
    Line.raw("Enter send  Ctrl-D quit (empty prompt)  Ctrl-C quit").render(footer, canvas)
    state.copy(prompt = prompt, liveState = liveState)
  }

  /** The agent harness as an application. */
  val app: StuiApp[State, Msg] = new StuiApp[State, Msg] {

    override def init(env: AppEnv): (State, Cmd[Msg]) =
      (
        State(env, TextInputState.empty, LogRing.empty(LiveBound), LogViewState.following, none[Run], 0, none[String]),
        Cmd.none,
      )

    override def onEvent(event: Event, state: State): Option[Msg] = event match {
      case Event.Key(key) if hasControl(key, 'c') => Msg.Quit("interrupted").some
      case Event.Key(key) if hasControl(key, 'd') && state.prompt.value.isEmpty => Msg.Quit("end of input").some
      case Event.Key(key) => Msg.Key(key).some
      case Event.Paste(text) => Msg.Paste(text).some
      case _ => none[Msg]
    }

    override def update(state: State, msg: Msg): (State, Cmd[Msg]) = msg match {
      case Msg.Quit(reason) => (state.copy(exit = reason.some), Cmd.exit)
      case Msg.Key(KeyEvent(KeyCode.Enter, _, _)) => (submit(state), Cmd.none)
      case Msg.Key(key) => (state.prompt.onKey(key).fold(state)(prompt => state.copy(prompt = prompt)), Cmd.none)
      case Msg.Paste(text) => (state.copy(prompt = state.prompt.insert(text)), Cmd.none)
      case Msg.Tick(_) => tick(state)
    }

    override def view(state: State): View[State] = View.stateful((area, canvas, current) => render(area, canvas, current))

    override def subscriptions(state: State): Sub[Msg] =
      state.run.fold(Sub.none: Sub[Msg])(_ => Sub.every(interval)(now => Msg.Tick(now)))

  }

}
