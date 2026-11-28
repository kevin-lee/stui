package stui.examples

import cats.{Eq, Hash, Show}
import cats.derived.strict.*
import cats.syntax.all.*
import refined4s.types.numeric.PosInt
import stui.app.{AppEnv, Cmd, StuiApp, Sub, View}
import stui.core.buffer.Canvas
import stui.core.event.{Event, KeyCode, KeyEvent}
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
  * run does, every script line shown live), and each finished turn printed above the UI with `Cmd.Print` on the tick after its last
  * line, so it lands in the terminal's scrollback under inline mode. On the alternate screen a print is buffered until exit, so the
  * finished turn stays in the live pane instead. The "agent" is a script, so the demo is deterministic. Enter sends a non-blank
  * prompt when no run is active, Ctrl+D on an empty prompt quits, Ctrl+C quits, a paste goes into the prompt, the other keys edit it,
  * and a release is ignored ([[Keys]]).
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

  /** A new run of `text`'s script with an empty prompt and live pane. */
  private def started(state: State, text: String): State =
    state.copy(
      prompt = TextInputState.empty,
      live = LogRing.empty(LiveBound),
      liveState = LogViewState.following,
      run = Run(script(text), 0).some,
    )

  /** The finished `run` printed above the UI. Inline, the live pane is cleared because the printed turn now sits in the scrollback; on
    * the alternate screen a print is buffered until exit, so the finished turn stays in the live pane until the next run.
    */
  private def finished(state: State, run: Run): (State, Cmd[Msg]) = {
    val turns = state.turns + 1
    (
      state.copy(live = if (state.env.isInline) LogRing.empty(LiveBound) else state.live, run = none[Run], turns = turns),
      Cmd.print(Text.of((Line.styled(s"turn ${turns.toString}", Style.empty.bold) +: run.lines.map(Line.raw))*)),
    )
  }

  /** Enter: a non-blank prompt starts a run when none is active, or when the active run has shown all its lines (an Enter that lands
    * in the batch of the print tick prints the finished turn first). Otherwise nothing changes, and the prompt keeps its text.
    */
  private def submit(state: State): (State, Cmd[Msg]) = {
    val text = state.prompt.value.trim
    state.run match {
      case _ if text.isEmpty => (state, Cmd.none)
      case None => (started(state, text), Cmd.none)
      case Some(run) if run.emitted >= run.lines.length =>
        finished(state, run) match {
          case (done, print) => (started(done, text), print)
        }
      case Some(_) => (state, Cmd.none)
    }
  }

  /** One tick: the next script line into the live pane, or, once every line is shown, the turn printed above the UI ([[finished]]). */
  private def tick(state: State): (State, Cmd[Msg]) =
    state.run match {
      case Some(run) =>
        run.lines.lift(run.emitted) match {
          case Some(line) =>
            (state.copy(live = state.live.append(Line.raw(line)), run = run.copy(emitted = run.emitted + 1).some), Cmd.none)
          case None => finished(state, run)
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
      case Event.Key(key) if Keys.isControl(key, 'c') => Msg.Quit("interrupted").some
      case Event.Key(key) if Keys.isControl(key, 'd') && state.prompt.value.isEmpty => Msg.Quit("end of input").some
      case Event.Key(key) if Keys.isPress(key) => Msg.Key(key).some
      case Event.Paste(text) => Msg.Paste(text).some
      case _ => none[Msg]
    }

    override def update(state: State, msg: Msg): (State, Cmd[Msg]) = msg match {
      case Msg.Quit(reason) => (state.copy(exit = reason.some), Cmd.exit)
      case Msg.Key(key) if key.code === KeyCode.Enter && Keys.isPlainPress(key) => submit(state)
      case Msg.Key(key) => (state.prompt.onKey(key).fold(state)(prompt => state.copy(prompt = prompt)), Cmd.none)
      case Msg.Paste(text) => (state.copy(prompt = state.prompt.insert(text)), Cmd.none)
      case Msg.Tick(_) => tick(state)
    }

    override def view(state: State): View[State] = View.stateful((area, canvas, current) => render(area, canvas, current))

    override def subscriptions(state: State): Sub[Msg] =
      state.run.fold(Sub.none: Sub[Msg])(_ => Sub.every(interval)(now => Msg.Tick(now)))

  }

}
