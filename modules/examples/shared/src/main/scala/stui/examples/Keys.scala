package stui.examples

import cats.syntax.all.*
import stui.core.event.{KeyCode, KeyEvent, KeyEventKind, KeyModifier}

/** The key tests the examples share (M3e review cycle 1): a command key acts on a press or a repeat, never on a release (which arrives
  * only when an application asks for `KeyReleaseEvents`), and a plain key has no Control, Alt, Super, Hyper, or Meta (Shift allowed),
  * so Ctrl+D or Alt+Q never fire a plain-letter command. Plain-letter commands are case-sensitive, as design doc 6.2 decodes a letter
  * with Shift exactly when it is upper case, so with Caps Lock on `q` arrives as `Q` and does not quit, in a legacy terminal as under
  * the kitty protocol. Control letters are case-insensitive ([[isControl]]), because Ctrl+C must always work.
  *
  * @author Kevin Lee
  * @since 2026-11-28
  */
object Keys {

  private val commandModifiers: List[KeyModifier] =
    List(KeyModifier.Control, KeyModifier.Alt, KeyModifier.Super, KeyModifier.Hyper, KeyModifier.Meta)

  /** A press or a repeat. */
  def isPress(key: KeyEvent): Boolean = key.kind =!= KeyEventKind.Release

  /** A press or a repeat with none of Control, Alt, Super, Hyper, or Meta. */
  def isPlainPress(key: KeyEvent): Boolean = isPress(key) && !commandModifiers.exists(key.modifiers.contains)

  /** A press or a repeat of the letter `c` with Control, in either case: under the kitty keyboard protocol a letter with Shift or Caps
    * Lock arrives in upper case with Shift added, so Ctrl+Shift+C is `Char('C')` with Shift and Control (review cycle 2).
    */
  def isControl(key: KeyEvent, c: Char): Boolean =
    isPress(key) && key.modifiers.contains(KeyModifier.Control) &&
      (key.code === KeyCode.Char(c.toLower) || key.code === KeyCode.Char(c.toUpper))

}
