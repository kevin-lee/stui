package stui.examples

import cats.syntax.all.*
import stui.core.event.{KeyCode, KeyEvent, KeyEventKind, KeyModifier}

/** The key tests the examples share (M3e review cycle 1): a command key acts on a press or a repeat, never on a release (which arrives
  * only when an application asks for `KeyReleaseEvents`), and a plain key has no Control, Alt, Super, Hyper, or Meta (Shift allowed),
  * so Ctrl+D or Alt+Q never fire a plain-letter command.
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

  /** A press or a repeat of `c` with Control. */
  def isControl(key: KeyEvent, c: Char): Boolean =
    isPress(key) && key.code === KeyCode.Char(c) && key.modifiers.contains(KeyModifier.Control)

}
