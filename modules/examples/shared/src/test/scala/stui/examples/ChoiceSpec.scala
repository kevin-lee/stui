package stui.examples

import hedgehog.*
import hedgehog.runner.*
import stui.testkit.Assertions

/** The example binary's argument grammar (M3e, issue 37): a name picks an example, `inline` after it selects inline mode, anything
  * else runs the demo under the M2c rule.
  *
  * @author Kevin Lee
  * @since 2026-11-28
  */
object ChoiceSpec extends Properties {

  private def parsed(args: String*): Choice = Choice.parse(args.toVector)

  override def tests: List[Test] = List(
    example("no arguments run the demo", Assertions.eqv(parsed(), Choice(Example.Demo, false, Vector.empty[String]))),
    example("inline alone runs the demo inline", Assertions.eqv(parsed("inline"), Choice(Example.Demo, true, Vector.empty[String]))),
    example("a name picks the example", Assertions.eqv(parsed("todo"), Choice(Example.Todo, false, Vector.empty[String]))),
    example(
      "a name then inline runs it inline",
      Assertions.eqv(parsed("todo", "inline"), Choice(Example.Todo, true, Vector.empty[String])),
    ),
    example(
      "the file browser keeps its directory argument",
      Assertions.eqv(parsed("files", "/tmp", "inline"), Choice(Example.Files, true, Vector("/tmp"))),
    ),
    example(
      "names are trimmed and compared in lower case",
      Assertions.eqv(parsed(" Agent "), Choice(Example.Agent, false, Vector.empty[String])),
    ),
    example("an unknown name runs the demo", Assertions.eqv(parsed("unknown"), Choice(Example.Demo, false, Vector.empty[String]))),
    example(
      "the demo is inline only when inline comes first",
      Assertions.eqv(parsed("x", "inline"), Choice(Example.Demo, false, Vector.empty[String])),
    ),
  )

}
