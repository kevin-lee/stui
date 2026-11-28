package stui.examples

import cats.syntax.all.*
import refined4s.types.numeric.PosInt
import stui.app.{Stui, StuiApp}
import stui.core.spi.{ScreenMode, TerminalFeature, TerminalOptions}

/** The one entry of the examples, compiled to the JVM, Native, and Node (design doc 10, M3b, extended in M3e): the argument grammar
  * is `[counter|todo|files|agent] [inline] [...]` ([[Choice.parse]]). With no example name it runs the demo as before: the alternate
  * screen, or with the argument `inline` a twelve-row inline UI on the normal screen (design doc 7.2), with mouse capture, bracketed
  * paste, and focus events. A named example runs on the alternate screen, or inline with `inline` (counter 5 rows, todo 12, files 14,
  * agent 10); `files` takes an optional start directory, relative to the working directory. No terminal type is named here:
  * [[Platform]] reads the arguments and exits with a code, and `Stui.run` owns the loop. Exit codes: 0 for a quit key and the
  * Control-C byte, 1 for an uncaught exception (the demo's `!` crash, the trace landing after the restore), 2 when standard input is
  * not a terminal, and 128 plus the signal number for SIGTERM and SIGINT.
  *
  * @author Kevin Lee
  * @since 2026-08-22
  */
object Main {

  def main(args: Array[String]): Unit = {
    val choice = Choice.parse(Platform.arguments(args))
    choice.example match {
      case Example.Demo => runDemo(choice.inline)
      case Example.Counter => launch("counter", Counter.app, options(choice.inline, PosInt(5)))
      case Example.Todo => launch("todo", Todo.app, options(choice.inline, PosInt(12), TerminalFeature.BracketedPaste))
      case Example.Files =>
        val cwd  = Platform.workingDirectory
        val root = choice.rest.headOption.fold(Files.normalize(cwd))(arg => Files.resolve(cwd, arg))
        launch("files", Files.app(root, Platform.listing), options(choice.inline, PosInt(14)))
      case Example.Agent => launch("agent", Agent.app, options(choice.inline, PosInt(10), TerminalFeature.BracketedPaste))
    }
  }

  private def options(inline: Boolean, rows: PosInt, features: TerminalFeature*): TerminalOptions =
    TerminalOptions.of(if (inline) ScreenMode.inlineOf(rows) else ScreenMode.AlternateScreen, features*)

  private def launch[Model, Msg](name: String, app: StuiApp[Model, Msg], options: TerminalOptions): Unit =
    Stui.run(app, options) {
      case Left(error) =>
        System.err.println(s"stui $name: ${error.show}")
        Platform.exit(2)
      case Right(_) => println(s"stui $name exited")
    }

  private def runDemo(inline: Boolean): Unit = {
    val screenMode = if (inline) ScreenMode.inlineOf(PosInt(12)) else ScreenMode.AlternateScreen
    val options    = TerminalOptions.of(
      screenMode,
      TerminalFeature.MouseCapture,
      TerminalFeature.BracketedPaste,
      TerminalFeature.FocusEvents,
    )
    Stui.run(Demo.app, options) {
      case Left(error) =>
        System.err.println(s"stui demo: ${error.show}")
        Platform.exit(2)
      case Right(state) => println(s"stui demo exited: ${state.exit.getOrElse("-")}")
    }
  }

}
