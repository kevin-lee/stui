package stui.examples

import cats.{Eq, Hash, Show}
import cats.derived.strict.*
import cats.syntax.all.*
import stui.app.{AppEnv, Cmd, StuiApp, View}
import stui.core.event.{Event, KeyCode, KeyEvent, KeyEventKind, KeyModifier}
import stui.core.text.{Line, Text}

/** The smallest whole application (M3e, issue 37): a number that `+` and `-` change, the README example.
  *
  * @author Kevin Lee
  * @since 2026-11-28
  */
object Counter {

  /** What the user can ask for. */
  enum Msg derives Eq, Show, Hash {
    case Increment
    case Decrement
    case Quit
  }

  /** `+`, `k`, or Up count up, `-`, `j`, or Down count down, `q` or Ctrl+C quit. */
  val app: StuiApp[Int, Msg] = new StuiApp[Int, Msg] {

    override def init(env: AppEnv): (Int, Cmd[Msg]) = (0, Cmd.none)

    override def onEvent(event: Event, count: Int): Option[Msg] = event match {
      /* a release arrives only when an application asks for key release events, so it is ignored */
      case Event.Key(KeyEvent(code, modifiers, kind)) if kind =!= KeyEventKind.Release =>
        /* Ctrl+C quits, in either case because the kitty keyboard protocol sends Ctrl+Shift+C as `C` with Shift and Control */
        if (modifiers.contains(KeyModifier.Control)) Option.when(code === KeyCode.Char('c') || code === KeyCode.Char('C'))(Msg.Quit)
        /* the other keys act only without a modifier other than Shift */
        else if (modifiers.remove(KeyModifier.Shift).isEmpty)
          code match {
            case KeyCode.Char('+') | KeyCode.Char('k') | KeyCode.Up => Msg.Increment.some
            case KeyCode.Char('-') | KeyCode.Char('j') | KeyCode.Down => Msg.Decrement.some
            case KeyCode.Char('q') => Msg.Quit.some
            case _ => none[Msg]
          }
        else none[Msg]
      case _ => none[Msg]
    }

    override def update(count: Int, msg: Msg): (Int, Cmd[Msg]) = msg match {
      case Msg.Increment => (count + 1, Cmd.none)
      case Msg.Decrement => (count - 1, Cmd.none)
      case Msg.Quit => (count, Cmd.exit)
    }

    override def view(count: Int): View[Int] =
      View.of(Text.of(Line.raw("stui counter"), Line.raw(s"count: ${count.toString}"), Line.raw("+ / - to change, q to quit")))

  }

}
