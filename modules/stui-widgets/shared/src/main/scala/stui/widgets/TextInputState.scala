package stui.widgets

import cats.{Eq, Hash, Show}
import cats.derived.strict.*
import cats.syntax.all.*
import refined4s.types.numeric.NonNegInt
import stui.core.event.{KeyCode, KeyEvent, KeyEventKind, KeyModifier}
import stui.core.internal.NonNegInts
import stui.unicode.Graphemes

import scala.annotation.tailrec

/** What a [[TextInput]] remembers between frames (M3e, issue 37): the single-line `text`, the `caret` as a UTF-16 offset into it, and
  * `scroll`, the first visible display column. The caret always ends on an extended grapheme cluster boundary: every operation and
  * the render correction snap it forward to the next boundary, because an insertion can join clusters (U+FE0F after ❤ joins the
  * cluster before it), so an offset survives where a cluster index would point at the wrong cluster. The operations are pure and
  * need no width policy; the scroll is corrected by [[TextInput.render]], which measures widths.
  *
  * @author Kevin Lee
  * @since 2026-11-28
  */
final case class TextInputState(text: String, caret: NonNegInt, scroll: NonNegInt) derives Eq, Show, Hash

object TextInputState {

  /** No text, the caret and the scroll at 0. */
  val empty: TextInputState = TextInputState("", NonNegInt(0), NonNegInt(0))

  /** The [[sanitized]] text with the caret at its end and no scroll. */
  def of(text: String): TextInputState = {
    val clean = sanitized(text)
    TextInputState(clean, NonNegInts.clamp(clean.length.toLong), NonNegInt(0))
  }

  /** The text a single-line field keeps: `"\r\n"` becomes one space, each of `\t`, `\n`, and `\r` becomes a space, and every other
    * C0 control, DEL, and C1 control is dropped. Format characters such as U+200D (ZWJ) and U+FE0F (VS16) are kept, because emoji
    * sequences need them.
    */
  def sanitized(text: String): String =
    text
      .replace("\r\n", " ")
      .flatMap {
        case '\t' | '\n' | '\r' => " "
        case c if c < ' ' || c.toInt === 0x7f || (c.toInt >= 0x80 && c.toInt <= 0x9f) => ""
        case c => c.toString
      }

  /** `caret` clamped into `0..text.length`, then moved forward to the nearest cluster boundary at or after it. */
  def snap(text: String, caret: Int): NonNegInt = {
    val clamped    = math.max(0, math.min(caret, text.length))
    val boundaries = Graphemes.boundaries(text)
    NonNegInts.clamp(boundaries.find(_ >= clamped).getOrElse(text.length).toLong)
  }

  /** The largest boundary below `caret`, 0 when there is none. */
  private def previousBoundary(text: String, caret: Int): Int = {
    val boundaries = Graphemes.boundaries(text)

    @tailrec
    def loop(i: Int, best: Int): Int =
      if (i >= boundaries.length || boundaries(i) >= caret) best else loop(i + 1, boundaries(i))

    loop(0, 0)
  }

  /** The smallest boundary above `caret`, the text length when there is none. */
  private def nextBoundary(text: String, caret: Int): Int =
    Graphemes.boundaries(text).find(_ > caret).getOrElse(text.length)

  /** Modifiers that make a key a command rather than text: Shift is not one of them. */
  private val commandModifiers: List[KeyModifier] =
    List(KeyModifier.Control, KeyModifier.Alt, KeyModifier.Super, KeyModifier.Hyper, KeyModifier.Meta)

  private def isPlain(key: KeyEvent): Boolean = !commandModifiers.exists(key.modifiers.contains)

  private def isControlOnly(key: KeyEvent): Boolean =
    key.modifiers.contains(KeyModifier.Control) && !commandModifiers.filterNot(_ === KeyModifier.Control).exists(key.modifiers.contains)

  extension (state: TextInputState) {

    /** The text. */
    def value: String = state.text

    /** The caret moved forward to a cluster boundary ([[snap]]). */
    def snapped: TextInputState = state.copy(caret = snap(state.text, state.caret.value))

    /** Splices the [[sanitized]] `s` in at the caret and moves the caret past it. This is the one entry point for text: typed keys,
      * pastes, and an application's own text all come through here, so a phase-2 Hangul composer can sit in front of it (design doc
      * 13, M3e).
      */
    def insert(s: String): TextInputState = {
      val base  = state.snapped
      val clean = sanitized(s)
      val at    = base.caret.value
      val text  = base.text.substring(0, at) + clean + base.text.substring(at)
      TextInputState(text, NonNegInts.clamp(at.toLong + clean.length.toLong), base.scroll).snapped
    }

    /** Removes the cluster before the caret (nothing at the start). */
    def deleteBackward: TextInputState = {
      val base = state.snapped
      val at   = base.caret.value
      if (at === 0) {
        base
      } else {
        val from = previousBoundary(base.text, at)
        TextInputState(base.text.substring(0, from) + base.text.substring(at), NonNegInts.clamp(from.toLong), base.scroll).snapped
      }
    }

    /** Removes the cluster after the caret (nothing at the end). */
    def deleteForward: TextInputState = {
      val base = state.snapped
      val at   = base.caret.value
      if (at >= base.text.length) {
        base
      } else {
        val to = nextBoundary(base.text, at)
        base.copy(text = base.text.substring(0, at) + base.text.substring(to)).snapped
      }
    }

    /** The caret to the previous cluster boundary (unchanged at the start). */
    def moveLeft: TextInputState = {
      val base = state.snapped
      base.copy(caret = NonNegInts.clamp(previousBoundary(base.text, base.caret.value).toLong))
    }

    /** The caret to the next cluster boundary (unchanged at the end). */
    def moveRight: TextInputState = {
      val base = state.snapped
      base.copy(caret = NonNegInts.clamp(nextBoundary(base.text, base.caret.value).toLong))
    }

    /** The caret to the start. */
    def home: TextInputState = state.copy(caret = NonNegInt(0))

    /** The caret to the end. */
    def end: TextInputState = state.copy(caret = NonNegInts.clamp(state.text.length.toLong))

    /** Removes everything before the caret (Ctrl+U). */
    def deleteToStart: TextInputState = {
      val base = state.snapped
      base.copy(text = base.text.substring(base.caret.value), caret = NonNegInt(0)).snapped
    }

    /** Removes everything from the caret to the end (Ctrl+K). */
    def deleteToEnd: TextInputState = {
      val base = state.snapped
      base.copy(text = base.text.substring(0, base.caret.value)).snapped
    }

    /** The default key map, `None` when the key is not a text-editing key, so the application can route it elsewhere. A release is
      * never handled. A character without Control, Alt, Super, Hyper, or Meta (Shift allowed) is inserted, a surrogate half included
      * (the next half completes the pair). Ctrl+A, Ctrl+E, Ctrl+U, and Ctrl+K are [[home]], [[end]], [[deleteToStart]], and
      * [[deleteToEnd]]. Backspace, Delete, Left, Right, Home, and End without those modifiers are the matching operations. A handled
      * key returns `Some` even when nothing changes.
      */
    def onKey(key: KeyEvent): Option[TextInputState] =
      if (key.kind === KeyEventKind.Release) {
        none[TextInputState]
      } else {
        key.code match {
          case KeyCode.Char(c) if isPlain(key) => state.insert(c.toString).some
          case KeyCode.Char('a') if isControlOnly(key) => state.home.some
          case KeyCode.Char('e') if isControlOnly(key) => state.end.some
          case KeyCode.Char('u') if isControlOnly(key) => state.deleteToStart.some
          case KeyCode.Char('k') if isControlOnly(key) => state.deleteToEnd.some
          case KeyCode.Backspace if isPlain(key) => state.deleteBackward.some
          case KeyCode.Delete if isPlain(key) => state.deleteForward.some
          case KeyCode.Left if isPlain(key) => state.moveLeft.some
          case KeyCode.Right if isPlain(key) => state.moveRight.some
          case KeyCode.Home if isPlain(key) => state.home.some
          case KeyCode.End if isPlain(key) => state.end.some
          case _ => none[TextInputState]
        }
      }

  }

}
