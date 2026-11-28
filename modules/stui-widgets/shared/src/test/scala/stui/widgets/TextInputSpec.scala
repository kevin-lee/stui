package stui.widgets

import cats.syntax.all.*
import hedgehog.*
import hedgehog.runner.*
import refined4s.types.numeric.NonNegInt
import stui.core.buffer.Buffer
import stui.core.frame.{Frame, RegionId}
import stui.core.geometry.{Position, Rect}
import stui.testkit.Assertions
import stui.testkit.laws.WidgetLaws
import stui.widgets.TextInput.*
import stui.widgets.gen.WidgetGens

import java.util.concurrent.atomic.AtomicReference

/** The [[TextInput]] contract laws, the fixed point, the caret placement that is the whole input-method contract on a terminal
  * (decision D19), and horizontal scrolling (M3e, issue 37).
  *
  * @author Kevin Lee
  * @since 2026-11-28
  */
object TextInputSpec extends Properties {

  private val outer: Rect = Rect(NonNegInt(0), NonNegInt(0), NonNegInt(24), NonNegInt(6))

  private inline def nn(inline n: Int): NonNegInt = NonNegInt(n)

  private def cps(codePoints: Int*): String =
    codePoints.foldLeft(new java.lang.StringBuilder)((builder, cp) => builder.appendCodePoint(cp)).toString

  /** The input rendered into a fresh `width` x 1 buffer: the frame with its recorded cursor, and the corrected state. */
  private def drawn(input: TextInput, width: Int, state: TextInputState): (Frame, TextInputState) = {
    val area     = Rect(nn(0), nn(0), NonNegInt.from(width).getOrElse(nn(0)), nn(1))
    val returned = new AtomicReference(state)
    val frame    = Frame.draw(Buffer.empty(area))(canvas => returned.set(input.render(area, canvas, state)))
    (frame, returned.get())
  }

  private def cursorAt(text: String, caret: Int, expectedX: Int): Result =
    drawn(TextInput.default, 10, TextInputState(text, NonNegInt.from(caret).getOrElse(nn(0)), nn(0))) match {
      case (frame, _) => Assertions.eqv(frame.cursor, Position(NonNegInt.from(expectedX).getOrElse(nn(0)), nn(0)).some)
    }

  private def atEnd(text: String, expectedX: Int): Result = cursorAt(text, text.length, expectedX)

  override def tests: List[Test] =
    WidgetLaws.laws("text input", WidgetGens.textInputWidget, outer) ++
      WidgetLaws.stateLaw("text input", WidgetGens.textInputInputs, outer) ++
      List(
        property(
          "a focused field records its cursor inside the field",
          for {
            state <- WidgetGens.textInputState.forAll
            width <- Gen.int(Range.linear(1, 20)).forAll
          } yield drawn(TextInput.default, width, state) match {
            case (frame, _) =>
              frame.cursor match {
                case Some(position) =>
                  Result
                    .assert(position.y.value === 0 && position.x.value < width)
                    .log(s"cursor ${position.show} outside a field of width ${width.toString}")
                case None => Result.failure.log("no cursor recorded")
              }
          },
        ),
        example("the caret after 한 is two columns along", atEnd("한", 2)),
        example("the caret after 日本 is four columns along", atEnd("日本", 4)),
        example("the caret after 😀 is two columns along", atEnd(cps(0x1f600), 2)),
        example("the caret after a VS16 sequence is two columns along", atEnd(cps(0x2764, 0xfe0f), 2)),
        example("the caret after a ZWJ family is two columns along", atEnd(cps(0x1f468, 0x200d, 0x1f469, 0x200d, 0x1f467), 2)),
        example("the caret between 한 and b is three columns along", cursorAt("a한b", 2, 3)),
        example("the caret in an empty field is at its start", atEnd("", 0)),
        example(
          "an unfocused field records no cursor",
          drawn(TextInput.default.withFocused(false), 10, TextInputState.of("abc")) match {
            case (frame, _) => Assertions.eqv(frame.cursor, none[Position])
          },
        ),
        example(
          "a caret at the end of long text scrolls the tail into view",
          drawn(TextInput.default, 5, TextInputState.of("0123456789")) match {
            case (frame, corrected) =>
              Result.all(
                List(
                  Assertions.grid(frame.buffer, Vector("6789 ")),
                  Assertions.eqv(frame.cursor, Position(nn(4), nn(0)).some),
                  Assertions.eqv(corrected.scroll, nn(6)),
                )
              )
          },
        ),
        example(
          "home scrolls back to the start",
          drawn(TextInput.default, 5, TextInputState("0123456789", nn(0), nn(6))) match {
            case (frame, corrected) =>
              Result.all(List(Assertions.grid(frame.buffer, Vector("01234")), Assertions.eqv(corrected.scroll, nn(0))))
          },
        ),
        example(
          "a wide syllable cut by the left edge is drawn as a blank",
          drawn(TextInput.default, 5, TextInputState.of("한한한한a")) match {
            case (frame, corrected) =>
              Result.all(
                List(
                  Assertions.grid(frame.buffer, Vector(" 한a ")),
                  Assertions.eqv(frame.cursor, Position(nn(4), nn(0)).some),
                  Assertions.eqv(corrected.scroll, nn(5)),
                )
              )
          },
        ),
        example(
          "a wide cluster at the caret scrolls in whole at the right edge",
          drawn(TextInput.default, 3, TextInputState("ab한", nn(2), nn(0))) match {
            case (frame, corrected) =>
              Result.all(
                List(
                  Assertions.grid(frame.buffer, Vector("b한")),
                  Assertions.eqv(frame.cursor, Position(nn(1), nn(0)).some),
                  Assertions.eqv(corrected.scroll, nn(1)),
                )
              )
          },
        ),
        example(
          "the region covers the whole area",
          drawn(TextInput.default.withRegion(RegionId("name")), 6, TextInputState.of("ab")) match {
            case (frame, _) =>
              Result.all(
                List(
                  Assertions.eqv(frame.regions.at(Position(nn(0), nn(0))), RegionId("name").some),
                  Assertions.eqv(frame.regions.at(Position(nn(5), nn(0))), RegionId("name").some),
                )
              )
          },
        ),
        example(
          "the placeholder is hidden while there is text",
          drawn(TextInput.default.withPlaceholder("hint"), 4, TextInputState.of("x")) match {
            case (frame, _) => Assertions.grid(frame.buffer, Vector("x   "))
          },
        ),
        example(
          "the placeholder is cut at the field width and the caret stays at the start",
          drawn(TextInput.default.withPlaceholder("type here"), 4, TextInputState.empty) match {
            case (frame, _) =>
              Result.all(
                List(Assertions.grid(frame.buffer, Vector("type")), Assertions.eqv(frame.cursor, Position(nn(0), nn(0)).some))
              )
          },
        ),
        example(
          "an empty area returns the state unchanged and records nothing",
          drawn(TextInput.default, 0, TextInputState("ab", nn(9), nn(4))) match {
            case (frame, corrected) =>
              Result.all(
                List(Assertions.eqv(corrected, TextInputState("ab", nn(9), nn(4))), Assertions.eqv(frame.cursor, none[Position]))
              )
          },
        ),
        example(
          "a block with no inner area returns the state unchanged and records no cursor", {
            val area     = Rect(nn(0), nn(0), nn(2), nn(2))
            val state    = TextInputState("ab", nn(9), nn(4))
            val returned = new AtomicReference(TextInputState.empty)
            val frame    = Frame.draw(Buffer.empty(area))(canvas =>
              returned.set(TextInput.default.withBlock(Block.bordered).render(area, canvas, state))
            )
            Result.all(List(Assertions.eqv(returned.get(), state), Assertions.eqv(frame.cursor, none[Position])))
          },
        ),
      )

}
