package stui.widgets

import cats.{Eq, Hash, Show}
import cats.derived.strict.*
import cats.syntax.all.*
import refined4s.types.numeric.NonNegInt
import stui.core.event.{KeyCode, KeyEvent, KeyEventKind, KeyModifier}
import stui.core.internal.NonNegInts
import stui.unicode.Graphemes
import stui.unicode.internal.CodePointProperties

import scala.annotation.tailrec

/** What a [[TextInput]] remembers between frames (M3e, issue 37): the single-line `text`, the `caret` as a UTF-16 offset into it, and
  * `scroll`, the first visible display column. The caret is always in `0..text.length` and never between the two halves of a surrogate
  * pair ([[normalized]]). It may sit inside an extended grapheme cluster: [[insert]] puts it right after the inserted text even when
  * that text joined the cluster after it, so typing a cluster one UTF-16 unit at a time (an emoji picker or an input-method commit
  * arrives that way) gives exactly the text that inserting it whole gives (review cycle 1, decision C1). The moves go to cluster
  * boundaries, so the next move leaves a caret that is inside a cluster. The operations are pure and need no width policy; the scroll
  * is corrected by [[TextInput.render]], which measures widths. The constructor does not sanitise: [[of]] and [[insert]] do, so an
  * application that builds a state directly owns what its text contains, lone surrogate halves included (a deletion can bring a lone
  * high half and a lone low half together into one code point).
  *
  * @author Kevin Lee
  * @since 2026-11-28
  */
final case class TextInputState(text: String, caret: NonNegInt, scroll: NonNegInt) derives Eq, Show, Hash

object TextInputState {

  /** No text, the caret and the scroll at 0. */
  val empty: TextInputState = TextInputState("", NonNegInt(0), NonNegInt(0))

  /** The [[sanitized]] text with the caret at its end and no scroll. */
  def of(text: String): TextInputState = empty.insert(text)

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

  /** A code point that joins the cluster before it as an extension: a mark, a variation selector, or a joiner. */
  private def isExtension(cp: Int): Boolean = {
    val gcb = CodePointProperties.graphemeClusterBreak(cp)
    gcb === CodePointProperties.Gcb.Extend || gcb === CodePointProperties.Gcb.ZWJ || gcb === CodePointProperties.Gcb.SpacingMark
  }

  /** A code point that belongs to the base before it rather than standing as a typed unit: a variation selector (VS1 to VS16 and the
    * ideographic variation selectors), an emoji modifier (skin tone), the combining keycap, or a tag (decision C5).
    */
  private def isEmojiPart(cp: Int): Boolean =
    (cp >= 0xfe00 && cp <= 0xfe0f) || (cp >= 0xe0100 && cp <= 0xe01ef) || (cp >= 0x1f3fb && cp <= 0x1f3ff) || cp === 0x20e3 ||
      (cp >= 0xe0020 && cp <= 0xe007f)

  /** The start of the code point that ends at `at` (above 0): two units back over a surrogate pair, one otherwise. Written out because
    * the Scala Native 0.5.12 javalib's `offsetByCodePoints(at, -1)` stops on the low half of a pair that starts at index 0.
    */
  private def codePointStartBefore(text: String, at: Int): Int =
    if (at >= 2 && Character.isLowSurrogate(text.charAt(at - 1)) && Character.isHighSurrogate(text.charAt(at - 2))) at - 2 else at - 1

  /** A Hangul jamo or syllable (GCB L, V, T, LV, or LVT). One that is not the first code point of its cluster joined it by rule GB6,
    * GB7, or GB8, and typing produces it as a unit of its own (decisions C5 and C9).
    */
  private def isHangul(cp: Int): Boolean = {
    val gcb = CodePointProperties.graphemeClusterBreak(cp)
    gcb === CodePointProperties.Gcb.L || gcb === CodePointProperties.Gcb.V || gcb === CodePointProperties.Gcb.T ||
    gcb === CodePointProperties.Gcb.LV || gcb === CodePointProperties.Gcb.LVT
  }

  /** The code point at `lastPoint` is an emoji modifier (a skin tone) after a code point that is not Extended_Pictographic, so it
    * modifies nothing and was picked on its own, after a letter or a space for example (decision C9).
    */
  private def isLoneModifier(text: String, lastPoint: Int): Boolean = {
    val cp = text.codePointAt(lastPoint)
    cp >= 0x1f3fb && cp <= 0x1f3ff && lastPoint > 0 &&
    !CodePointProperties.isExtendedPictographic(text.codePointAt(codePointStartBefore(text, lastPoint)))
  }

  /** The code point at `at` is an Indic consonant that a virama joined to the cluster from `start` (rule GB9c): an InCB Consonant with
    * an InCB Linker before it, only InCB Extend or Linker code points in between.
    */
  private def joinedByConjunct(text: String, start: Int, at: Int): Boolean = {

    /* walks back over InCB Extend and Linker code points, remembering whether a Linker was seen */
    @tailrec
    def linkedBefore(position: Int, linked: Boolean): Boolean =
      if (position <= start) {
        linked
      } else {
        val before = codePointStartBefore(text, position)
        val incb   = CodePointProperties.indicConjunctBreak(text.codePointAt(before))
        if (incb === CodePointProperties.InCB.Linker) linkedBefore(before, true)
        else if (incb === CodePointProperties.InCB.Extend) linkedBefore(before, linked)
        else linked
      }

    CodePointProperties.indicConjunctBreak(text.codePointAt(at)) === CodePointProperties.InCB.Consonant && linkedBefore(at, false)
  }

  /** Where Backspace on a boundary starts removing, in the cluster that starts at `start` and whose last code point starts at
    * `lastPoint` (decisions C5, C7, and C9). The last code point goes alone when typing produces it as a unit of its own: a combining
    * mark or joiner that is not an emoji part, a skin tone after something that is not an emoji, a Hangul jamo or syllable after the
    * first code point, or an Indic consonant joined by a virama. Otherwise, after a run of prepended marks, everything after the run
    * goes (at most the last code point, so a cluster of prepended marks loses one). Otherwise the whole cluster goes.
    */
  private def backspaceFrom(text: String, start: Int, lastPoint: Int): Int = {
    val cp = text.codePointAt(lastPoint)
    if (lastPoint <= start) start
    else if (
      (isExtension(cp) && !isEmojiPart(cp)) || isLoneModifier(text, lastPoint) || isHangul(cp) || joinedByConjunct(text, start, lastPoint)
    ) lastPoint
    else if (isPrepend(text.codePointAt(start))) math.min(prependRunEnd(text, start, lastPoint), lastPoint)
    else start
  }

  /** The end of the run of prepended marks that starts at `from`, never past `limit`. */
  @tailrec
  private def prependRunEnd(text: String, from: Int, limit: Int): Int =
    if (from >= limit || !isPrepend(text.codePointAt(from))) from
    else prependRunEnd(text, from + Character.charCount(text.codePointAt(from)), limit)

  /** A code point that joins the cluster after it (a prepended concatenation mark). */
  private def isPrepend(cp: Int): Boolean = CodePointProperties.graphemeClusterBreak(cp) === CodePointProperties.Gcb.Prepend

  /** The largest boundary below `caret`, 0 when there is none. */
  private def previousBoundary(text: String, caret: Int): Int = previousBoundaryIn(Graphemes.boundaries(text), caret)

  /** The largest of `boundaries` below `caret`, 0 when there is none, for a caller that has the boundaries already. */
  private def previousBoundaryIn(boundaries: Array[Int], caret: Int): Int = {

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

  /** `c` is the ASCII letter `lower` in either case. */
  private def isAsciiLetter(c: Char, lower: Char): Boolean = c === lower || c === lower.toUpper

  private def isControlOnly(key: KeyEvent): Boolean =
    key.modifiers.contains(KeyModifier.Control) && !commandModifiers.filterNot(_ === KeyModifier.Control).exists(key.modifiers.contains)

  extension (state: TextInputState) {

    /** The text. */
    def value: String = state.text

    /** The caret clamped and stepped off the middle of a surrogate pair ([[normalize]]). */
    def normalized: TextInputState = state.copy(caret = normalize(state.text, state.caret.value))

    /** Splices the [[sanitized]] `s` in at the caret and puts the caret right after it, even when the inserted text joined the cluster
      * after it, so inserting a sanitised string unit by unit and inserting it whole give the same state (a law). A low surrogate that
      * no high surrogate precedes, in the text or in `s`, becomes U+FFFD (decision C2), and an empty sanitised `s` changes nothing but
      * the caret's normalisation. This is the one entry point for text: typed keys, pastes, and an application's own text all come
      * through here, so a phase-2 Hangul composer can sit in front of it (design doc 13, M3e).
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
        /* defensive: after the cleaning no low half can follow the caret, so the normalisation never moves it */
        TextInputState(text, NonNegInts.clamp(at.toLong + clean.length.toLong), base.scroll).normalized
      }
    }

    /** Removes what was typed last before the caret (nothing at the start), decisions C3, C5, C7, and C9. From a caret inside a cluster
      * (right after a unit was typed into it) that is the one code point before the caret. On a boundary it is the last code point of
      * the cluster before the caret when typing produces that code point as a unit of its own: a combining mark or joiner, an Indic
      * consonant joined by a virama, a Hangul jamo or syllable after the first code point, or a skin tone after something that is not
      * an emoji. So Backspace after typing a ZWJ, an accent, the second consonant of a conjunct, a jamo, or a lone skin tone removes
      * only that. After a prepended mark, it is everything that follows the mark, so the mark stays. Emoji parts go with their emoji
      * base, so any other cluster goes whole: a flag, an emoji with a variation selector, a skin tone, a keycap, or tags, a finished
      * emoji ZWJ sequence, and a precomposed syllable.
      */
    def deleteBackward: TextInputState = {
      val base = state.normalized
      val at   = base.caret.value
      if (at === 0) {
        base
      } else {
        val text       = base.text
        val lastPoint  = codePointStartBefore(text, at)
        val boundaries = Graphemes.boundaries(text)
        val from       =
          if (!boundaries.contains(at)) lastPoint
          else backspaceFrom(text, previousBoundaryIn(boundaries, at), lastPoint)
        TextInputState(text.substring(0, from) + text.substring(at), NonNegInts.clamp(from.toLong), base.scroll).normalized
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
          /* either case: under the kitty keyboard protocol Ctrl+A with Caps Lock or Shift arrives as `A` with Shift and Control.
           * ASCII only, so U+212A KELVIN SIGN is not Ctrl+K. */
          case KeyCode.Char(c) if isControlOnly(key) && isAsciiLetter(c, 'a') => state.home.some
          case KeyCode.Char(c) if isControlOnly(key) && isAsciiLetter(c, 'e') => state.end.some
          case KeyCode.Char(c) if isControlOnly(key) && isAsciiLetter(c, 'u') => state.deleteToStart.some
          case KeyCode.Char(c) if isControlOnly(key) && isAsciiLetter(c, 'k') => state.deleteToEnd.some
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
