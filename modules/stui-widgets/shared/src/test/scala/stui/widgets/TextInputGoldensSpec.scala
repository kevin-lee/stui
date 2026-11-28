package stui.widgets

import cats.syntax.all.*
import hedgehog.*
import hedgehog.runner.*
import refined4s.types.numeric.NonNegInt
import stui.core.buffer.Buffer
import stui.core.frame.Frame
import stui.core.geometry.{Position, Rect}
import stui.testkit.Assertions
import stui.widgets.TextInput.*

/** The [[TextInput]] golden grids under both glyph sets (M3e, issue 37): Korean and ASCII with the caret at the end, the placeholder,
  * and Japanese scrolled so that the caret stays visible, each with the recorded cursor.
  *
  * @author Kevin Lee
  * @since 2026-11-28
  */
object TextInputGoldensSpec extends Properties {

  private val area: Rect = Rect(NonNegInt(0), NonNegInt(0), NonNegInt(12), NonNegInt(3))

  private def golden(set: BorderSet, state: TextInputState, rows: Vector[String], cursorX: Int): Result = {
    val input = TextInput.default.withBlock(Block.bordered.withBorderSet(set)).withPlaceholder("type here")
    val frame = Frame.draw(Buffer.empty(area))(canvas => input.render(area, canvas, state): Unit)
    Result.all(
      List(
        Assertions.grid(frame.buffer, rows),
        Assertions.eqv(frame.cursor, Position(NonNegInt.from(cursorX).getOrElse(NonNegInt(0)), NonNegInt(1)).some),
      )
    )
  }

  private def framed(set: BorderSet, inner: String): Vector[String] =
    if (set === BorderSet.ascii) Vector("+----------+", s"|$inner|", "+----------+")
    else Vector("┌──────────┐", s"│$inner│", "└──────────┘")

  private def cases(set: BorderSet, name: String): List[Test] = List(
    example(
      s"Korean and ASCII with the caret at the end ($name)",
      golden(set, TextInputState.of("한글 abc"), framed(set, "한글 abc  "), 9),
    ),
    example(
      s"the placeholder on an empty field ($name)",
      golden(set, TextInputState.empty, framed(set, "type here "), 1),
    ),
    example(
      s"Japanese scrolled to keep the caret visible ($name)",
      golden(set, TextInputState.of("日本語のテキスト"), framed(set, " テキスト "), 10),
    ),
  )

  /** A five-column block, three inner columns: the second syllable of `한한` with the caret at 0 is cut by the right edge. */
  private def rightEdge(set: BorderSet, name: String): Test =
    example(
      s"a wide syllable cut by the right edge stays blank and the border survives ($name)", {
        val small = Rect(NonNegInt(0), NonNegInt(0), NonNegInt(5), NonNegInt(3))
        val input = TextInput.default.withBlock(Block.bordered.withBorderSet(set))
        val frame =
          Frame.draw(Buffer.empty(small))(canvas => input.render(small, canvas, TextInputState("한한", NonNegInt(0), NonNegInt(0))): Unit)
        val rows  =
          if (set === BorderSet.ascii) Vector("+---+", "|한 |", "+---+")
          else Vector("┌───┐", "│한 │", "└───┘")
        Result.all(
          List(Assertions.grid(frame.buffer, rows), Assertions.eqv(frame.cursor, Position(NonNegInt(1), NonNegInt(1)).some))
        )
      },
    )

  override def tests: List[Test] =
    cases(BorderSet.plain, "plain") ++ cases(BorderSet.ascii, "ascii") ++
      List(rightEdge(BorderSet.plain, "plain"), rightEdge(BorderSet.ascii, "ascii"))

}
