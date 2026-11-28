package stui.examples

import cats.{Eq, Hash, Show}
import cats.derived.strict.*
import cats.syntax.all.*

/** The applications the one example binary can run (M3e, issue 37).
  *
  * @author Kevin Lee
  * @since 2026-11-28
  */
enum Example derives Eq, Show, Hash {
  case Demo
  case Counter
  case Todo
  case Files
  case Agent
}

/** What the command line asked for: the example, whether it runs inline (design doc 7.2), and the arguments left after the name and
  * `inline` (the file browser's start directory).
  *
  * @author Kevin Lee
  * @since 2026-11-28
  */
final case class Choice(example: Example, inline: Boolean, rest: Vector[String]) derives Eq, Show, Hash

object Choice {

  private val named: Map[String, Example] =
    Map("counter" -> Example.Counter, "todo" -> Example.Todo, "files" -> Example.Files, "agent" -> Example.Agent)

  /* ASCII lower case by hand: java.util.Locale is absent on the Scala.js and Scala Native javalibs */
  private def key(arg: String): String = arg.trim.map(c => if (c >= 'A' && c <= 'Z') (c + 32).toChar else c)

  /** The argument grammar `[counter|todo|files|agent] [inline] [...]`, names compared trimmed and in lower case. A first argument that
    * names an example picks it, `inline` anywhere after it selects inline mode, and the other later arguments are kept in `rest`. Any
    * other command line runs the demo under today's rule: inline when the first argument is `inline`.
    */
  def parse(args: Vector[String]): Choice =
    args.headOption.flatMap(arg => named.get(key(arg))) match {
      case Some(example) =>
        val later = args.drop(1)
        Choice(example, later.exists(arg => key(arg) === "inline"), later.filterNot(arg => key(arg) === "inline"))
      case None => Choice(Example.Demo, args.headOption.exists(arg => key(arg) === "inline"), Vector.empty[String])
    }

}
