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
  * `scroll`, the first visible display column. The caret is always in `0..text.length` and never between the two halves of a surrogate
  * pair ([[normalized]]). It may sit inside an extended grapheme cluster: [[insert]] puts it right after the inserted text even when
  * that text joined the cluster after it, so typing a cluster one UTF-16 unit at a time (an emoji picker or an input-method commit
  * arrives that way) gives exactly the text that inserting it whole gives (review cycle 1, decision C1). The moves go to cluster
  * boundaries, so the next move leaves a caret that is inside a cluster. The operations are pure and need no width policy; the scroll
  * is corrected by [[TextInput.render]], which measures widths. The constructor does not sanitise: [[of]] and [[insert]] do, so an
  * application that builds a state directly owns what its text contains.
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

  /** The text a single-line field keeps: `"\r\n"` becomes one space, each line break (`\n`, `\r`, U+0085, U+2028, U+2029) and `\t`
    * becomes a space, and every other C0 control, DEL, and C1 control is dropped. Format characters are kept: U+200D (ZWJ) and U+FE0F
    * (VS16) because emoji sequences need them, and the bidirectional controls because right-to-left text needs them. None of them
    * reaches the terminal, because the canvas draws no zero-width cluster.
    */
  def sanitized(text: String): String =
    text
      .replace("\r\n", " ")
      .flatMap {
        case '\t' | '\n' | '\r' | '\u0085' | '\u2028' | '\u2029' => " "
        case c if c < ' ' || c.toInt === 0x7f || (c.toInt >= 0x80 && c.toInt <= 0x9f) => ""
        case c => c.toString
      }

  /** `caret` clamped into `0..text.length` and stepped forward off the middle of a surrogate pair. */
  def normalize(text: String, caret: Int): NonNegInt = {
    val clamped = math.max(0, math.min(caret, text.length))
    val inPair  =
      clamped > 0 && clamped < text.length && Character.isHighSurrogate(text.charAt(clamped - 1)) &&
        Character.isLowSurrogate(text.charAt(clamped))
    NonNegInts.clamp((if (inPair) clamped + 1 else clamped).toLong)
  }

  /** `text` with every low surrogate that no high surrogate precedes replaced by U+FFFD (same length). Typing never needs such a
    * half, because a typed low half always lands right after its high half, and keeping one would let a later typed high half pair
    * with it and reorder the text (review cycle 2, decision C2).
    */
  private def withoutLoneLows(text: String): String =
    if (!text.exists(Character.isLowSurrogate)) text
    else
      text
        .indices
        .map { i =>
          val c = text.charAt(i)
          if (Character.isLowSurrogate(c) && !(i > 0 && Character.isHighSurrogate(text.charAt(i - 1)))) '\uFFFD' else c
        }
        .mkString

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

    /** The caret clamped and stepped off the middle of a surrogate pair ([[normalize]]). */
    def normalized: TextInputState = state.copy(caret = normalize(state.text, state.caret.value))

    /** Splices the [[sanitized]] `s` in at the caret and puts the caret right after it, even when the inserted text joined the cluster
      * after it, so inserting a sanitised string unit by unit and inserting it whole give the same state (a law). A low surrogate that
      * no high surrogate precedes, in the text or in `s`, becomes U+FFFD (decision C2), and an empty sanitised `s` changes nothing. This
      * is the one entry point for text: typed keys, pastes, and an application's own text all come through here, so a phase-2 Hangul
      * composer can sit in front of it (design doc 13, M3e).
      */
    def insert(s: String): TextInputState = {
      val base  = state.normalized
      val clean = sanitized(s)
      val at    = base.caret.value
      if (clean.isEmpty) {
        base
      } else {
        val existing = withoutLoneLows(base.text)
        val text     = withoutLoneLows(existing.substring(0, at) + clean + existing.substring(at))
        TextInputState(text, NonNegInts.clamp(at.toLong + clean.length.toLong), base.scroll).normalized
      }
    }

    /** Removes the cluster before the caret, or, from a caret inside a cluster (right after a unit was typed into it), the one code
      * point before the caret (nothing at the start).
      */
    def deleteBackward: TextInputState = {
      val base = state.normalized
      val at   = base.caret.value
      if (at === 0) {
        base
      } else {
        val text       = base.text
        val onBoundary = Graphemes.boundaries(text).contains(at)
        val pair       = at >= 2 && Character.isLowSurrogate(text.charAt(at - 1)) && Character.isHighSurrogate(text.charAt(at - 2))
        val from       = if (onBoundary) previousBoundary(text, at) else if (pair) at - 2 else at - 1
        TextInputState(base.text.substring(0, from) + base.text.substring(at), NonNegInts.clamp(from.toLong), base.scroll).normalized
      }
    }

    /** Removes the text from the caret to the next cluster boundary (nothing at the end). */
    def deleteForward: TextInputState = {
      val base = state.normalized
      val at   = base.caret.value
      if (at >= base.text.length) {
        base
      } else {
        val to = nextBoundary(base.text, at)
        base.copy(text = base.text.substring(0, at) + base.text.substring(to)).normalized
      }
    }

    /** The caret to the previous cluster boundary (unchanged at the start). */
    def moveLeft: TextInputState = {
      val base = state.normalized
      base.copy(caret = NonNegInts.clamp(previousBoundary(base.text, base.caret.value).toLong))
    }

    /** The caret to the next cluster boundary (unchanged at the end). */
    def moveRight: TextInputState = {
      val base = state.normalized
      base.copy(caret = NonNegInts.clamp(nextBoundary(base.text, base.caret.value).toLong))
    }

    /** The caret to the start. */
    def home: TextInputState = state.copy(caret = NonNegInt(0))

    /** The caret to the end. */
    def end: TextInputState = state.copy(caret = NonNegInts.clamp(state.text.length.toLong))

    /** Removes everything before the caret (Ctrl+U). */
    def deleteToStart: TextInputState = {
      val base = state.normalized
      base.copy(text = base.text.substring(base.caret.value), caret = NonNegInt(0))
    }

    /** Removes everything from the caret to the end (Ctrl+K). */
    def deleteToEnd: TextInputState = {
      val base = state.normalized
      base.copy(text = base.text.substring(0, base.caret.value))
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
