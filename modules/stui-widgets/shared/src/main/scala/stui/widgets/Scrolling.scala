package stui.widgets

import cats.syntax.all.*
import refined4s.types.numeric.NonNegInt
import stui.core.geometry.Size
import stui.core.internal.NonNegInts

/** The scrolling semantics of the scroll-view family, stated once (design doc 6.6, decision D21, M2a): offsets are cells (rows and
  * columns of the rendered content), clamping happens during render through the returned state - the largest useful offset is
  * `max(0, content - viewport)` per axis - content shorter than its viewport anchors at the top left with offset 0, and a resize
  * simply re-clamps a saved offset at the next render. Item-based offsets (the M2b widget catalogue) reuse [[maxOffset]] and
  * [[clampOffset]] over item counts instead of cells.
  *
  * @author Kevin Lee
  * @since 2026-08-30
  */
object Scrolling {

  /** The largest useful offset: `content - viewport` floored at 0 (0 when the content fits the viewport). */
  def maxOffset(content: NonNegInt, viewport: NonNegInt): NonNegInt =
    NonNegInts.clamp(content.value.toLong - viewport.value.toLong)

  /** `offset` clamped into `0..maxOffset(content, viewport)`. */
  def clampOffset(offset: NonNegInt, content: NonNegInt, viewport: NonNegInt): NonNegInt = {
    val max = maxOffset(content, viewport)
    if (offset.value <= max.value) offset else max
  }

  /** Both axes clamped: rows against the heights, columns against the widths. */
  def clampScroll(scroll: Scroll, content: Size, viewport: Size): Scroll =
    Scroll(
      clampOffset(scroll.rows, content.height, viewport.height),
      clampOffset(scroll.columns, content.width, viewport.width),
    )

  /** The keep-visible rule (M3e, issue 37): the smallest move of `offset` that shows the cells `[target, target + e)` in a viewport of
    * `viewport` cells, where `e` is `extent` raised to 1 and lowered to the viewport. A target left of the window moves the window to
    * it, a target running past the right edge moves the window just far enough, and a target already shown keeps the offset. It is
    * the cell analogue of the item rule that keeps a list's selection visible, and `TextInput` keeps its caret visible with it. An
    * empty viewport keeps the offset. The result is a fixed point: revealing again with it returns it.
    */
  def reveal(offset: NonNegInt, target: NonNegInt, extent: NonNegInt, viewport: NonNegInt): NonNegInt =
    if (viewport.value === 0) {
      offset
    } else {
      val e   = math.min(math.max(extent.value, 1), viewport.value).toLong
      val end = target.value.toLong + e
      if (target.value < offset.value) target
      else if (end > offset.value.toLong + viewport.value.toLong) NonNegInts.clamp(end - viewport.value.toLong)
      else offset
    }

  /** The offset moved by the deltas, floored at 0 and saturated at `Int.MaxValue` per axis. The upper clamp is render's job
    * ([[clampScroll]] through the returned state), so "to the end" is a huge delta plus the render clamp.
    */
  def scrolledBy(scroll: Scroll, deltaRows: Int, deltaColumns: Int): Scroll =
    Scroll(
      NonNegInts.clamp(scroll.rows.value.toLong + deltaRows.toLong),
      NonNegInts.clamp(scroll.columns.value.toLong + deltaColumns.toLong),
    )

}
