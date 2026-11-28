package stui.widgets

import cats.syntax.all.*
import hedgehog.*
import hedgehog.runner.*
import refined4s.types.numeric.NonNegInt
import stui.core.event.{KeyCode, KeyEvent, KeyEventKind, KeyModifier, KeyModifiers}
import stui.testkit.Assertions
import stui.testkit.gen.NastyGens
import stui.unicode.Graphemes
import stui.unicode.internal.CodePointProperties
import stui.widgets.TextInputState.*
import stui.widgets.gen.WidgetGens

/** The [[TextInputState]] editing laws (M3e, issue 37, review cycle 1): the caret stays in range and never splits a surrogate pair,
  * typing a string unit by unit equals inserting it whole (decision C1), the moves land on cluster boundaries and invert each other, no
  * control reaches the text, the ASCII round trip, and the cluster-correct examples (surrogate halves, VS16, a joining mark, a flag, a
  * ZWJ family, a prepend, and jamo typed in front of existing text).
  *
  * @author Kevin Lee
  * @since 2026-11-28
  */
object TextInputStateSpec extends Properties {

  private inline def nn(inline n: Int): NonNegInt = NonNegInt(n)

  private def press(code: KeyCode): KeyEvent = KeyEvent.press(code)

  private def ctrl(c: Char): KeyEvent = KeyEvent.pressWith(KeyCode.Char(c), KeyModifiers(KeyModifier.Control))

  private def ctrlShift(c: Char): KeyEvent =
    KeyEvent.pressWith(KeyCode.Char(c), KeyModifiers(KeyModifier.Shift, KeyModifier.Control))

  private def typed(state: TextInputState, chars: Char*): TextInputState =
    chars.foldLeft(state)((s, c) => s.onKey(press(KeyCode.Char(c))).getOrElse(s))

  private def onBoundary(state: TextInputState): Result =
    Result
      .assert(Graphemes.boundaries(state.text).contains(state.caret.value) && state.caret.value <= state.text.length)
      .log(s"caret ${state.caret.value.toString} not on a boundary of ${hex(state.text)}")

  /** The caret invariant of decision C1: in `0..text.length`, never between the two halves of a surrogate pair. */
  private def wellPlaced(state: TextInputState): Result = {
    val c      = state.caret.value
    val inPair =
      c > 0 && c < state.text.length && Character.isHighSurrogate(state.text.charAt(c - 1)) &&
        Character.isLowSurrogate(state.text.charAt(c))
    Result
      .assert(c <= state.text.length && !inPair)
      .log(s"caret ${c.toString} out of range or inside a surrogate pair of ${hex(state.text)}")
  }

  private def cps(codePoints: Int*): String =
    codePoints.foldLeft(new java.lang.StringBuilder)((builder, cp) => builder.appendCodePoint(cp)).toString

  /** Types `s` one UTF-16 unit at a time, the way the decoder delivers it. */
  private def typedString(state: TextInputState, s: String): TextInputState =
    s.foldLeft(state)((acc, c) => acc.onKey(press(KeyCode.Char(c))).getOrElse(acc))

  /** Texts that join across an insertion or a deletion: flags, ZWJ sequences, jamo, prepends, and marks. */
  private val joining: Gen[String] =
    Gen.element1(
      cps(0x1f1f0, 0x1f1f7),
      cps(0x1f1fa, 0x1f1f8),
      cps(0x1f1fa),
      cps(0x1f468, 0x200d),
      cps(0x1f600),
      cps(0x1100),
      cps(0x1161),
      cps(0x11a8),
      cps(0xd55c),
      cps(0x0600),
      cps(0x0301),
      "x",
    )

  /** Nasty text mixed with joining pieces, sanitised as `insert` keeps it. */
  private val joinText: Gen[String] =
    Gen
      .choice1(
        NastyGens.text(Range.linear(0, 6)),
        joining.list(Range.linear(0, 4)).map(_.mkString),
        NastyGens.surrogateInjected(Range.linear(0, 6)),
      )
      .map(TextInputState.sanitized)

  private val grinning: String = new String(Character.toChars(0x1f600))

  /** Characters a terminal delivers one `Char` at a time: ASCII, Hangul, kana, the halves of 😀, VS16, a combining acute. */
  private val keyChar: Gen[Char] =
    Gen.frequency1(
      6 -> Gen.char(' ', '~'),
      2 -> Gen.element1('한', '글', '日', 'の', 'ア'),
      2 -> Gen.element1(grinning.charAt(0), grinning.charAt(1), cps(0x1f1f0).charAt(0), cps(0x1f1f0).charAt(1)),
      1 -> Gen.element1('❤', '️', '́', '‍'),
    )

  /** Keys of every kind `onKey` sees: text, Control letters, the six editing keys, a release, Enter, Escape, Alt text. */
  private val key: Gen[KeyEvent] =
    Gen.frequency1(
      8 -> keyChar.map(c => press(KeyCode.Char(c))),
      2 -> Gen.element1('a', 'e', 'u', 'k', 'x').map(ctrl),
      4 -> Gen.element1(KeyCode.Backspace, KeyCode.Delete, KeyCode.Left, KeyCode.Right, KeyCode.Home, KeyCode.End).map(press),
      1 -> keyChar.map(c => KeyEvent.of(KeyCode.Char(c), KeyModifiers.empty, KeyEventKind.Release)),
      1 -> Gen.element1(KeyCode.Enter, KeyCode.Escape, KeyCode.Up).map(press),
      1 -> keyChar.map(c => KeyEvent.pressWith(KeyCode.Char(c), KeyModifiers(KeyModifier.Alt))),
    )

  /** Named pure operations, so a failure log shows the sequence. */
  private val operation: Gen[(String, TextInputState => TextInputState)] =
    Gen.frequency1(
      3 -> Gen
        .choice1(NastyGens.text(Range.linear(0, 3)), joining, NastyGens.surrogateInjected(Range.linear(0, 3)))
        .map(s => (s"insert ${hex(s)}", (state: TextInputState) => state.insert(s))),
      1 -> Gen.element1(
        ("deleteBackward", (s: TextInputState) => s.deleteBackward),
        ("deleteForward", (s: TextInputState) => s.deleteForward),
        ("moveLeft", (s: TextInputState) => s.moveLeft),
        ("moveRight", (s: TextInputState) => s.moveRight),
        ("home", (s: TextInputState) => s.home),
        ("end", (s: TextInputState) => s.end),
        ("deleteToStart", (s: TextInputState) => s.deleteToStart),
        ("deleteToEnd", (s: TextInputState) => s.deleteToEnd),
      ),
    )

  private def hasControl(text: String): Boolean =
    text.exists(c => c < ' ' || c.toInt === 0x7f || (c.toInt >= 0x80 && c.toInt <= 0x9f))

  override def tests: List[Test] = List(
    property(
      "every operation keeps the caret in range and off the middle of a surrogate pair",
      for {
        start <- WidgetGens.textInputState.forAll
        ops   <- operation.list(Range.linear(1, 20)).forAll
      } yield {
        val end = ops.foldLeft(start)((s, op) => op._2(s))
        wellPlaced(end).log(ops.map(_._1).mkString(", "))
      },
    ),
    property(
      "every key sequence keeps the caret in range and off the middle of a surrogate pair",
      for {
        start <- WidgetGens.textInputState.forAll
        keys  <- key.list(Range.linear(1, 30)).forAll
      } yield wellPlaced(keys.foldLeft(start.normalized)((s, k) => s.onKey(k).getOrElse(s))),
    ),
    property(
      "moveLeft and moveRight land on a cluster boundary from any caret",
      for {
        start <- WidgetGens.textInputState.forAll
      } yield Result.all(List(onBoundary(start.moveLeft), onBoundary(start.moveRight))),
    ),
    property(
      "typing a string one unit at a time equals inserting it whole, from any caret",
      for {
        text  <- joinText.forAll
        caret <- Gen.int(Range.linear(0, text.length)).forAll
        s     <- joinText.forAll
      } yield {
        val start      = TextInputState(text, NonNegInt.from(caret).getOrElse(nn(0)), nn(0)).normalized
        val typedState = typedString(start, s)
        val whole      = start.insert(s)
        Result
          .assert(typedState === whole)
          .log(
            s"text ${hex(start.text)} caret ${start.caret.value.toString} s ${hex(s)}: typed ${hex(typedState.text)} caret " +
              s"${typedState.caret.value.toString}, whole ${hex(whole.text)} caret ${whole.caret.value.toString}"
          )
      },
    ).withTests(500),
    property(
      "no C0, DEL, or C1 control reaches the text through insert",
      for {
        pieces <- Gen.choice1(NastyGens.text(Range.linear(0, 4)), NastyGens.controlRun).list(Range.linear(1, 8)).forAll
      } yield {
        val end = pieces.foldLeft(TextInputState.empty)((s, piece) => s.insert(piece))
        Result.assert(!hasControl(end.text)).log(s"control kept in ${hex(end.text)}")
      },
    ),
    property(
      "moveLeft then moveRight returns to a caret above 0",
      for {
        start <- WidgetGens.textInputState.forAll
      } yield {
        val s = start.copy(caret = snapForward(start.text, start.caret.value))
        if (s.caret.value > 0) Assertions.eqv(s.moveLeft.moveRight, s) else Result.success
      },
    ),
    property(
      "ASCII inserted then deleted cluster by cluster restores the state",
      for {
        text   <- Gen.string(Gen.char(' ', '~'), Range.linear(0, 12)).forAll
        caret  <- Gen.int(Range.linear(0, text.length)).forAll
        insert <- Gen.string(Gen.char(' ', '~'), Range.linear(0, 6)).forAll
      } yield {
        val start = TextInputState(text, NonNegInt.from(caret).getOrElse(nn(0)), nn(0))
        val back  = (1 to insert.length).foldLeft(start.insert(insert))((s, _) => s.deleteBackward)
        Assertions.eqv(back, start)
      },
    ),
    example(
      "the two surrogate halves of an emoji make one cluster with the caret after it",
      Assertions.eqv(typed(TextInputState.empty, grinning.charAt(0), grinning.charAt(1)), TextInputState(grinning, nn(2), nn(0))),
    ),
    example(
      "VS16 typed after its base joins it, the caret after the cluster",
      Assertions.eqv(typed(TextInputState.empty, '❤', '️'), TextInputState("❤️", nn(2), nn(0))),
    ),
    example(
      "a base inserted before a lone mark joins it and the caret stays right after the base",
      Assertions.eqv(TextInputState(cps(0x0301), nn(0), nn(0)).insert("e"), TextInputState("e" + cps(0x0301), nn(1), nn(0))),
    ),
    example(
      "a flag typed unit by unit in front of a flag keeps both flags",
      Assertions.eqv(
        typedString(TextInputState(cps(0x1f1f0, 0x1f1f7), nn(0), nn(0)), cps(0x1f1fa, 0x1f1f8)).text,
        cps(0x1f1fa, 0x1f1f8, 0x1f1f0, 0x1f1f7),
      ),
    ),
    example(
      "a ZWJ family typed unit by unit in front of an emoji stays whole",
      Assertions.eqv(
        typedString(TextInputState(grinning, nn(0), nn(0)), cps(0x1f468, 0x200d, 0x1f469, 0x200d, 0x1f467)).text,
        cps(0x1f468, 0x200d, 0x1f469, 0x200d, 0x1f467) + grinning,
      ),
    ),
    example(
      "a prepend and a digit typed in front of digits keep their order",
      Assertions.eqv(typedString(TextInputState("12", nn(0), nn(0)), cps(0x0600) + "3").text, cps(0x0600) + "312"),
    ),
    example(
      "jamo typed in front of a syllable keep their order",
      Assertions.eqv(
        typedString(TextInputState(cps(0xd55c), nn(0), nn(0)), cps(0x1100, 0x1161)).text,
        cps(0x1100, 0x1161, 0xd55c),
      ),
    ),
    example(
      "Backspace after a partly typed flag removes only the typed half",
      Assertions.eqv(
        typedString(TextInputState(cps(0x1f1f0, 0x1f1f7), nn(0), nn(0)), cps(0x1f1fa)).deleteBackward,
        TextInputState(cps(0x1f1f0, 0x1f1f7), nn(0), nn(0)),
      ),
    ),
    example(
      "a deletion that joins its neighbours keeps the caret where the deleted text was",
      Result.all(
        List(
          Assertions.eqv(
            TextInputState(cps(0x1100) + "x" + cps(0x1161), nn(2), nn(0)).deleteBackward,
            TextInputState(cps(0x1100, 0x1161), nn(1), nn(0)),
          ),
          Assertions.eqv(
            TextInputState(cps(0x1100) + "x" + cps(0x1161), nn(1), nn(0)).deleteForward,
            TextInputState(cps(0x1100, 0x1161), nn(1), nn(0)),
          ),
        )
      ),
    ),
    example(
      "a caret between the halves of a pair is stepped past the pair",
      Assertions.eqv(TextInputState(grinning, nn(1), nn(0)).normalized.caret, nn(2)),
    ),
    example(
      "U+0085, U+2028, and U+2029 insert as spaces and the bidirectional controls are kept",
      Assertions.eqv(
        TextInputState.sanitized("a" + cps(0x85) + "b" + cps(0x2028) + "c" + cps(0x2029) + "d" + cps(0x202e) + "e"),
        "a b c d" + cps(0x202e) + "e",
      ),
    ),
    example(
      "Backspace after an emoji removes both halves",
      Assertions.eqv(TextInputState.of(s"a$grinning").deleteBackward, TextInputState("a", nn(1), nn(0))),
    ),
    example(
      "line breaks and tabs insert as spaces",
      Assertions.eqv(TextInputState.empty.insert("a\r\nb\tc").text, "a b c"),
    ),
    example(
      "a release is not handled",
      Assertions.eqv(TextInputState.empty.onKey(KeyEvent.of(KeyCode.Char('a'), KeyModifiers.empty, KeyEventKind.Release)), none),
    ),
    example("Ctrl+X is not handled", Assertions.eqv(TextInputState.empty.onKey(ctrl('x')), none)),
    example("Enter is not handled", Assertions.eqv(TextInputState.empty.onKey(press(KeyCode.Enter)), none)),
    example(
      "Backspace at the start is handled and changes nothing",
      Assertions.eqv(TextInputState.of("ab").home.onKey(press(KeyCode.Backspace)), TextInputState("ab", nn(0), nn(0)).some),
    ),
    example(
      "a Shift letter is inserted",
      Assertions.eqv(
        TextInputState.empty.onKey(KeyEvent.pressWith(KeyCode.Char('A'), KeyModifiers(KeyModifier.Shift))),
        TextInputState("A", nn(1), nn(0)).some,
      ),
    ),
    example(
      "Ctrl+A, Ctrl+E, Ctrl+U, and Ctrl+K",
      Result.all(
        List(
          Assertions.eqv(TextInputState.of("한글").onKey(ctrl('a')).map(_.caret), nn(0).some),
          Assertions.eqv(TextInputState.of("한글").home.onKey(ctrl('e')).map(_.caret), nn(2).some),
          Assertions.eqv(TextInputState.of("한글").moveLeft.onKey(ctrl('u')), TextInputState("글", nn(0), nn(0)).some),
          Assertions.eqv(TextInputState.of("한글").moveLeft.onKey(ctrl('k')), TextInputState("한", nn(1), nn(0)).some),
        )
      ),
    ),
    example(
      "the editing keys through onKey",
      Result.all(
        List(
          Assertions.eqv(TextInputState.of("한글").onKey(press(KeyCode.Left)).map(_.caret), nn(1).some),
          Assertions.eqv(TextInputState.of("한글").home.onKey(press(KeyCode.Right)).map(_.caret), nn(1).some),
          Assertions.eqv(TextInputState.of("한글").onKey(press(KeyCode.Home)).map(_.caret), nn(0).some),
          Assertions.eqv(TextInputState.of("한글").home.onKey(press(KeyCode.End)).map(_.caret), nn(2).some),
          Assertions.eqv(TextInputState.of("한글").home.onKey(press(KeyCode.Delete)), TextInputState("글", nn(0), nn(0)).some),
          Assertions.eqv(TextInputState.of("한글").onKey(press(KeyCode.Backspace)), TextInputState("한", nn(1), nn(0)).some),
        )
      ),
    ),
    example(
      "Shift does not stop an editing key, Alt and Ctrl+Alt stop every key",
      Result.all(
        List(
          Assertions.eqv(
            TextInputState.of("ab").onKey(KeyEvent.pressWith(KeyCode.Left, KeyModifiers(KeyModifier.Shift))).map(_.caret),
            nn(1).some,
          ),
          Assertions.eqv(TextInputState.of("ab").onKey(KeyEvent.pressWith(KeyCode.Char('x'), KeyModifiers(KeyModifier.Alt))), none),
          Assertions.eqv(TextInputState.of("ab").onKey(KeyEvent.pressWith(KeyCode.Left, KeyModifiers(KeyModifier.Alt))), none),
          Assertions.eqv(
            TextInputState.of("ab").onKey(KeyEvent.pressWith(KeyCode.Char('a'), KeyModifiers(KeyModifier.Control, KeyModifier.Alt))),
            none,
          ),
        )
      ),
    ),
    example(
      "a repeated key is handled like a press",
      Assertions.eqv(
        TextInputState.empty.onKey(KeyEvent.of(KeyCode.Char('a'), KeyModifiers.empty, KeyEventKind.Repeat)),
        TextInputState("a", nn(1), nn(0)).some,
      ),
    ),
    example(
      "deleteForward removes the whole emoji after the caret",
      Assertions.eqv(TextInputState.of(s"a$grinning").home.moveRight.deleteForward, TextInputState("a", nn(1), nn(0))),
    ),
    example(
      "moveRight crosses a ZWJ family in one step",
      Assertions.eqv(TextInputState(family, nn(0), nn(0)).moveRight.caret.value, family.length),
    ),
    example(
      "insert in the middle puts the caret after the inserted text",
      Assertions.eqv(TextInputState.of("ac").moveLeft.insert("b"), TextInputState("abc", nn(2), nn(0))),
    ),
    example(
      "of sanitises the text and puts the caret at its end",
      Assertions.eqv(TextInputState.of("a\tb\u0007c\u009b"), TextInputState("a bc", nn(4), nn(0))),
    ),
    example(
      "an emoji typed in front of a lone low surrogate stays whole, the lone half becomes U+FFFD",
      Result.all(
        List(
          Assertions
            .eqv(typedString(TextInputState("\uDE01", nn(0), nn(0)), cps(0x1f601)), TextInputState(cps(0x1f601) + "\uFFFD", nn(2), nn(0))),
          Assertions.eqv(TextInputState("\uDE01", nn(0), nn(0)).insert(cps(0x1f601)), TextInputState(cps(0x1f601) + "\uFFFD", nn(2), nn(0))),
        )
      ),
    ),
    example(
      "Backspace right after a typed ZWJ removes only the ZWJ", {
        val start = TextInputState(cps(0x1f468, 0x1f600), nn(2), nn(0))
        Assertions.eqv(typedString(start, cps(0x200d)).deleteBackward, start)
      },
    ),
    example(
      "deleteForward and moveRight from inside a cluster stop at its end",
      Result.all(
        List(
          Assertions.eqv(
            TextInputState(cps(0x1f1fa, 0x1f1f0, 0x1f1f7), nn(2), nn(0)).deleteForward,
            TextInputState(cps(0x1f1fa, 0x1f1f7), nn(2), nn(0)),
          ),
          Assertions.eqv(TextInputState(cps(0x1f1fa, 0x1f1f0, 0x1f1f7), nn(2), nn(0)).moveRight.caret, nn(4)),
        )
      ),
    ),
    example(
      "a deletion that leaves a surrogate pair split around the caret steps the caret past the pair",
      Result.all(
        List(
          Assertions.eqv(TextInputState("\uD83Dx\uDE00", nn(2), nn(0)).deleteBackward.caret, nn(2)),
          Assertions.eqv(TextInputState("\uD83Dx\uDE00", nn(1), nn(0)).deleteForward.caret, nn(2)),
        )
      ),
    ),
    example(
      "the C1 range ends at U+009F and U+00A0 is kept",
      Assertions.eqv(TextInputState.sanitized("a\u009fb\u00a0c"), "ab\u00a0c"),
    ),
    example(
      "Super, Hyper, and Meta letters are not handled",
      Result.all(
        List(KeyModifier.Super, KeyModifier.Hyper, KeyModifier.Meta).map(m =>
          Assertions.eqv(TextInputState.empty.onKey(KeyEvent.pressWith(KeyCode.Char('c'), KeyModifiers(m))), none)
        )
      ),
    ),
    example(
      "deleteToEnd at the end and deleteToStart at the start change nothing",
      Result.all(
        List(
          Assertions.eqv(TextInputState.of("ab").deleteToEnd, TextInputState.of("ab")),
          Assertions.eqv(TextInputState.of("ab").home.deleteToStart, TextInputState.of("ab").home),
        )
      ),
    ),
    example(
      "Ctrl+A, Ctrl+E, Ctrl+U, and Ctrl+K also act in upper case with Shift (the kitty protocol under Caps Lock)",
      Result.all(
        List(
          Assertions.eqv(TextInputState.of("ab").onKey(ctrlShift('A')).map(_.caret), nn(0).some),
          Assertions.eqv(TextInputState.of("ab").home.onKey(ctrlShift('E')).map(_.caret), nn(2).some),
          Assertions.eqv(TextInputState.of("ab").moveLeft.onKey(ctrlShift('U')), TextInputState("b", nn(0), nn(0)).some),
          Assertions.eqv(TextInputState.of("ab").moveLeft.onKey(ctrlShift('K')), TextInputState("a", nn(1), nn(0)).some),
        )
      ),
    ),
    example(
      "Backspace after a typed extension at the end of the text removes only that extension",
      Result.all(
        List(
          Assertions.eqv(TextInputState.of(cps(0x1f468)).insert(cps(0x200d)).deleteBackward, TextInputState.of(cps(0x1f468))),
          Assertions.eqv(TextInputState.of("e").insert(cps(0x0301)).deleteBackward, TextInputState.of("e")),
          Assertions.eqv(TextInputState.of(cps(0x0600)).insert("a").deleteBackward, TextInputState.of(cps(0x0600))),
        )
      ),
    ),
    example(
      "Backspace removes a flag, a ZWJ family, a precomposed syllable, and emoji with their parts whole",
      Result.all(
        List(
          cps(0x1f1f0, 0x1f1f7),
          family,
          cps(0xd55c),
          cps(0x2764, 0xfe0f),
          cps(0x1f937, 0x200d, 0x2640, 0xfe0f),
          cps(0x1f44d, 0x1f3fd),
          cps(0x31, 0xfe0f, 0x20e3),
          cps(0x1f3f4, 0xe0067, 0xe0062, 0xe0065, 0xe006e, 0xe0067, 0xe007f),
        ).map(text => Assertions.eqv(TextInputState.of(text).deleteBackward, TextInputState.empty).log(hex(text)))
      ),
    ),
    example(
      "a ❤ typed with VS16 then Backspace removes the whole emoji",
      Assertions.eqv(TextInputState.of(cps(0x2764)).insert(cps(0xfe0f)).deleteBackward, TextInputState.empty),
    ),
    example(
      "Backspace after a typed conjunct consonant, final jamo, vowel jamo, or vowel sign removes only that",
      Result.all(
        List(
          (typedString(TextInputState.empty, cps(0x0915, 0x094d, 0x0937)), cps(0x0915, 0x094d)),
          (TextInputState.of(cps(0xd55c)).insert(cps(0x11a8)), cps(0xd55c)),
          (TextInputState.of(cps(0x1100)).insert(cps(0x1161)), cps(0x1100)),
          (TextInputState.of(cps(0x0915)).insert(cps(0x093f)), cps(0x0915)),
        ).map {
          case (typedState, kept) => Assertions.eqv(typedState.deleteBackward, TextInputState.of(kept)).log(hex(typedState.text))
        }
      ),
    ),
    property(
      "Backspace on a boundary removes the whole previous cluster, exactly its last code point, or what follows its prepended marks",
      for {
        text  <- joinText.forAll
        index <- Gen.int(Range.linear(1, 20)).forAll
      } yield {
        val bounds = Graphemes.boundaries(text)
        if (bounds.length < 2) Result.success
        else {
          val i         = math.min(index, bounds.length - 1)
          val at        = bounds(i)
          val pair      = at >= 2 && Character.isLowSurrogate(text.charAt(at - 1)) && Character.isHighSurrogate(text.charAt(at - 2))
          val lastPoint = if (pair) at - 2 else at - 1
          val result    = TextInputState(text, NonNegInt.from(at).getOrElse(nn(0)), nn(0)).deleteBackward.text
          val whole     = text.substring(0, bounds(i - 1)) + text.substring(at)
          val one       = text.substring(0, lastPoint) + text.substring(at)
          val prepends  = prependRunEnd(text, bounds(i - 1), lastPoint)
          val marked    = text.substring(0, prepends) + text.substring(at)
          Result
            .assert(result === whole || result === one || result === marked)
            .log(s"text ${hex(text)} caret ${at.toString}: ${hex(result)}")
        }
      },
    ),
    example(
      "an empty insert keeps a lone low half and only normalises the caret",
      Result.all(
        List(
          Assertions.eqv(TextInputState("\uDE00b", nn(2), nn(0)).insert(""), TextInputState("\uDE00b", nn(2), nn(0))),
          Assertions.eqv(TextInputState(grinning, nn(1), nn(0)).insert(""), TextInputState(grinning, nn(2), nn(0))),
          Assertions.eqv(TextInputState("", nn(1), nn(0)).insert(""), TextInputState.empty),
        )
      ),
    ),
    example(
      "deleteToStart, deleteToEnd, and moveLeft from a caret between pair halves never split the pair",
      Result.all(
        List(
          Assertions.eqv(TextInputState(grinning + "x", nn(1), nn(0)).deleteToStart, TextInputState("x", nn(0), nn(0))),
          Assertions.eqv(TextInputState(grinning + "x", nn(1), nn(0)).deleteToEnd, TextInputState(grinning, nn(2), nn(0))),
          Assertions.eqv(TextInputState(grinning + "x", nn(1), nn(0)).moveLeft.caret, nn(0)),
        )
      ),
    ),
    example(
      "of is insert into an empty state, so it cleans a lone low half",
      Assertions.eqv(TextInputState.of("\uDE00b"), TextInputState("\uFFFDb", nn(2), nn(0))),
    ),
    example(
      "a non-ASCII letter that lowercases to a, e, u, or k is not a command",
      /* U+212A KELVIN SIGN, whose lower case is the ASCII k */
      Assertions.eqv(TextInputState.of("ab").moveLeft.onKey(ctrl('K')), none[TextInputState]),
    ),
    example(
      "Backspace after a prepended mark removes everything after the mark run, and an extension typed after it alone",
      Result.all(
        List(
          (cps(0x0600, 0x2764, 0xfe0f), cps(0x0600)),
          (cps(0x0600, 0x1f1f0, 0x1f1f7), cps(0x0600)),
          (cps(0x0600, 0x1f44d, 0x1f3fd), cps(0x0600)),
          (cps(0x0600, 0x0600, 0x61), cps(0x0600, 0x0600)),
          (cps(0x0600, 0x0600), cps(0x0600)),
        ).map { case (text, kept) => Assertions.eqv(TextInputState.of(text).deleteBackward, TextInputState.of(kept)).log(hex(text)) } ++
          List(
            Assertions.eqv(TextInputState.of(cps(0x0600, 0x61)).insert(cps(0x0301)).deleteBackward, TextInputState.of(cps(0x0600, 0x61)))
          )
      ),
    ),
    example(
      "an emoji part from either end of each of its ranges goes whole with its base",
      Result.all(
        List(0xfe00, 0xfe0e, 0xfe0f, 0xe0100, 0xe01ef, 0x1f3fb, 0x1f3ff, 0x20e3, 0xe0020, 0xe007f).map { part =>
          Assertions.eqv(TextInputState.of(cps(0x2764)).insert(cps(part)).deleteBackward, TextInputState.empty).log(f"U+$part%04X")
        }
      ),
    ),
    example(
      "a skin tone after a letter or a space goes alone, after an emoji base it goes with the base",
      Result.all(
        List(
          Assertions.eqv(TextInputState.of("a").insert(cps(0x1f3fd)).deleteBackward, TextInputState.of("a")),
          Assertions.eqv(TextInputState.of(" ").insert(cps(0x1f3fd)).deleteBackward, TextInputState.of(" ")),
          Assertions.eqv(TextInputState.of(cps(0x1f44d)).insert(cps(0x1f3fd)).deleteBackward, TextInputState.empty),
        )
      ),
    ),
    example(
      "a Hangul jamo or syllable typed after a leading consonant goes alone",
      Result.all(
        List(cps(0x1100), cps(0xac00), cps(0xac01)).map { typed =>
          Assertions.eqv(TextInputState.of(cps(0x1100)).insert(typed).deleteBackward, TextInputState.of(cps(0x1100))).log(hex(typed))
        }
      ),
    ),
    example(
      "moveLeft and moveRight from an out-of-range caret clamp first",
      Result.all(
        List(
          Assertions.eqv(TextInputState("ab", nn(5), nn(0)).moveLeft, TextInputState("ab", nn(1), nn(0))),
          Assertions.eqv(TextInputState("ab", nn(5), nn(0)).moveRight, TextInputState("ab", nn(2), nn(0))),
        )
      ),
    ),
  )

  /** The end of the run of prepended marks from `from`, never past `limit` (the oracle of decision C7). */
  @scala.annotation.tailrec
  private def prependRunEnd(text: String, from: Int, limit: Int): Int =
    if (from >= limit || CodePointProperties.graphemeClusterBreak(text.codePointAt(from)) =!= CodePointProperties.Gcb.Prepend) from
    else prependRunEnd(text, from + Character.charCount(text.codePointAt(from)), limit)

  /** UTF-16 units in hex, so a failing log with a lone surrogate prints cleanly. */
  private def hex(s: String): String = s.map(c => f"${c.toInt}%04X").mkString(" ")

  /** The nearest cluster boundary at or after `caret`, clamped into the text. */
  private def snapForward(text: String, caret: Int): NonNegInt = {
    val clamped = math.max(0, math.min(caret, text.length))
    NonNegInt.from(Graphemes.boundaries(text).find(_ >= clamped).getOrElse(text.length)).getOrElse(nn(0))
  }

  /** A ZWJ family, one cluster of eight UTF-16 units. */
  private val family: String =
    List(0x1f468, 0x200d, 0x1f469, 0x200d, 0x1f467).foldLeft(new java.lang.StringBuilder)((b, cp) => b.appendCodePoint(cp)).toString

}
