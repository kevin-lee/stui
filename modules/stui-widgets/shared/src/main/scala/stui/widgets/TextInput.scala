package stui.widgets

import cats.{Eq, Hash, Show}
import cats.derived.strict.*
import cats.syntax.all.*
import refined4s.types.numeric.NonNegInt
import stui.core.buffer.Canvas
import stui.core.frame.RegionId
import stui.core.geometry.{Position, Rect}
import stui.core.internal.NonNegInts
import stui.core.style.Style
import stui.core.widget.StatefulWidget
import stui.unicode.Graphemes

/** A single-line text field (M3e, issue 37) over a [[TextInputState]], the first widget that owns a caret. The caret moves and
  * Delete removes by extended grapheme cluster, and Backspace removes what was typed last ([[TextInputState]]). The caret column
  * counts display width, so the caret after `한` sits two columns along.
  *
  * The caret is the whole terminal-side input-method contract (design doc decision D19): the input method is a client of the terminal
  * emulator, which paints the preedit at the hardware cursor and sends only the committed text, so placing the cursor in the right
  * cell and leaving it visible is everything Stui can do for an input method and everything it must do. The widget records the caret
  * through `Canvas.cursor` when `focused` is true; a `View` cursor still overrides it (D8 over D18).
  *
  * The text scrolls horizontally with [[Scrolling.reveal]] over `Scrolling.clampOffset` (content width plus one cell for a caret at
  * the end), the shared scrolling rules of design doc 6.6. Each cluster is written alone, so no two clusters can join on the canvas,
  * and a cluster cut by either edge of the field is not drawn (its cells stay blank, the `ScrollView` rule). A caret inside a cluster
  * (after a partly typed cluster, decision C1) draws at the end column of that cluster. A text of display width 0 (empty, or only
  * zero-width clusters) shows `placeholder` in `placeholderStyle`. The field is the first row of the inner area. The widget owns its
  * area (style patch, block), so it does not implement `Measurable` (design doc 6.4, R3).
  *
  * @author Kevin Lee
  * @since 2026-11-28
  */
final case class TextInput(
  block: Option[Block],
  style: Style,
  placeholder: String,
  placeholderStyle: Style,
  focused: Boolean,
  region: Option[RegionId],
) extends StatefulWidget[TextInputState] derives Eq, Show, Hash {

  /* the method lives in the class body because it implements the StatefulWidget trait member */
  /** Patches `style` over the target, renders the block, draws the visible clusters of the first inner row, records the caret when
    * focused and the region when configured, and returns the state with the caret normalised and the scroll corrected. An empty target or
    * inner area corrects nothing and returns the state unchanged.
    */
  override def render(area: Rect, canvas: Canvas, state: TextInputState): TextInputState = {
    val target = area.intersection(canvas.area)
    if (target.isEmpty) {
      state
    } else {
      canvas.patchStyle(target, style)
      block.foreach(_.render(target, canvas))
      val inner     = block.fold(target)(_.inner(target))
      val corrected =
        if (inner.isEmpty) state
        else renderField(Rect(inner.x, inner.y, inner.width, NonNegInt(1)), canvas, state)
      region.foreach(id => canvas.region(id, target))
      corrected
    }
  }

  private def renderField(field: Rect, canvas: Canvas, state: TextInputState): TextInputState = {
    val s          = state.normalized
    val text       = s.text
    val boundaries = Graphemes.boundaries(text)
    val clusters   = boundaries.length - 1
    val widths     = Array.tabulate(clusters)(i => math.min(2, canvas.policy.clusterWidth(text, boundaries(i), boundaries(i + 1))))
    val columns    = widths.scanLeft(0)(_ + _)
    val textWidth  = columns(clusters)
    /* the first boundary at or after the caret: the caret itself, or the end of the cluster it is inside (decision C1), one rule for
     * the column and the extent (decision C2) */
    val next       = math.max(0, boundaries.indexWhere(_ >= s.caret.value))
    val caretCol   = columns(next)
    val extent     = if (next >= clusters) 1 else math.max(1, widths(next))
    val viewport   = field.width
    val scroll     = Scrolling.reveal(
      Scrolling.clampOffset(s.scroll, NonNegInts.clamp(textWidth.toLong + 1L), viewport),
      NonNegInts.clamp(caretCol.toLong),
      NonNegInts.clamp(extent.toLong),
      viewport,
    )
    val left       = scroll.value
    val right      = left.toLong + viewport.value.toLong
    if (textWidth === 0 && placeholder.nonEmpty) {
      canvas.putStringMax(Position(field.x, field.y), placeholder, placeholderStyle, viewport)
    } else {
      (0 until clusters).foreach { i =>
        val w     = widths(i)
        val start = columns(i)
        if (w > 0 && start >= left && start.toLong + w.toLong <= right) {
          canvas.putStringMax(
            Position(NonNegInts.clamp(field.x.value.toLong + (start - left).toLong), field.y),
            text.substring(boundaries(i), boundaries(i + 1)),
            Style.empty,
            NonNegInts.clamp(w.toLong),
          )
        } else {
          ()
        }
      }
    }
    if (focused) canvas.cursor(Position(NonNegInts.clamp(field.x.value.toLong + (caretCol - left).toLong), field.y)) else ()
    s.copy(scroll = scroll)
  }

}

object TextInput {

  /** No block, no styles, no placeholder, focused, no region. */
  val default: TextInput = TextInput(none[Block], Style.empty, "", Style.empty, true, none[RegionId])

  extension (input: TextInput) {

    /** Draws the field inside the block. */
    def withBlock(block: Block): TextInput = input.copy(block = block.some)

    /** The style patched over the whole area. */
    def withStyle(style: Style): TextInput = input.copy(style = style)

    /** The text shown while the field is empty. */
    def withPlaceholder(text: String): TextInput = input.copy(placeholder = text)

    /** The style of the placeholder text. */
    def withPlaceholderStyle(style: Style): TextInput = input.copy(placeholderStyle = style)

    /** Whether the field records the caret (only the focused input should). */
    def withFocused(focused: Boolean): TextInput = input.copy(focused = focused)

    /** Records `id` over the whole area. */
    def withRegion(id: RegionId): TextInput = input.copy(region = id.some)

  }

}
