# stui
STUI (Scala Terminal User Interface) is a TUI library for Scala. It is pronounced as STOO-ee (phonetic spelling: /stˈuː.i/).

STUI is in 0.x. The API can change in any 0.x release before 1.0.

## Getting STUI

STUI is published for the JVM, Scala.js and Scala Native, for Scala 3. Add the modules you need.

sbt 1 (with the Scala.js or Scala Native plugin, `%%%` picks the platform's artifact):

```scala
libraryDependencies ++= List(
  "io.kevinlee" %%% "stui-app"     % "0.1.0",
  "io.kevinlee" %%% "stui-widgets" % "0.1.0",
  "io.kevinlee" %%% "stui-testkit" % "0.1.0" % Test,
)
```

sbt 2 (`%%` picks the platform's artifact from the project's `platform` setting):

```scala
libraryDependencies ++= List(
  "io.kevinlee" %% "stui-app"     % "0.1.0",
  "io.kevinlee" %% "stui-widgets" % "0.1.0",
  "io.kevinlee" %% "stui-testkit" % "0.1.0" % Test,
)
```

| Module | Contents |
|---|---|
| `stui-unicode` | Grapheme cluster segmentation and display width |
| `stui-core` | Geometry, styles, text, `Buffer` and diff, the `Widget` type class, layout, events |
| `stui-widgets` | `Block`, `Paragraph`, `ScrollView`, `ListView`, `Table`, `Tabs`, `Gauge`, `Scrollbar`, `LogView`, `TextInput` |
| `stui-terminal` | The ANSI writer, the input decoder, and the JVM, Scala Native and Node.js backends |
| `stui-app` | The Elm Architecture (TEA) runtime and the headless `Simulator` |
| `stui-testkit` | `TestBackend`, `ManualClock`, `ManualScheduler`, hedgehog generators and law suites |

## Example

A counter as a complete application: the model is an `Int`, keys become messages in `onEvent`, `update` is pure, and `view` returns
the widget to draw. The same source runs on the JVM, Scala Native, and Node
(`modules/examples/shared/src/main/scala/stui/examples/Counter.scala`).

```scala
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
```

Run it, and the other examples (`todo`, `files`, `agent`, or no name for the demo, with `inline` for an inline UI), in a real
terminal:

```sh
# JVM
sbt examplesJVM/writeRuntimeClasspath
java -cp "$(cat modules/examples/jvm/target/runtime-classpath.txt)" stui.examples.Main counter

# Scala Native
sbt examplesNative/nativeLink
modules/examples/native/target/scala-3.3.8/examples counter

# Node
sbt examplesJS/fastLinkJS
node modules/examples/js/target/scala-3.3.8/examples-fastopt/main.js counter
```
