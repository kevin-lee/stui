package stui.examples

import cats.{Eq, Hash, Show}
import cats.derived.strict.*
import cats.syntax.all.*
import refined4s.types.numeric.NonNegInt
import stui.app.{AppEnv, Cmd, StuiApp, View}
import stui.core.buffer.Canvas
import stui.core.event.{Event, KeyCode, KeyEvent, KeyModifier}
import stui.core.geometry.Rect
import stui.core.internal.NonNegInts
import stui.core.layout.{Axis, Constraint, Direction}
import stui.core.style.Style
import stui.core.text.Line
import stui.widgets.{Block, BorderSet, ListItem, ListView, Selection, TextInput, TextInputState}
import stui.widgets.ListView.*
import stui.widgets.TextInput.*
import stui.widgets.TextInputState.*

/** A todo list (M3e, issue 37): list selection, editing through [[TextInput]], and state that survives the corrections the widgets
  * return. The application is modal. In browse mode Up / `k` and Down / `j` move, Home and End jump, Space toggles, `a` adds, `e`
  * edits, `d` deletes, and `q` quits. In add or edit mode the keys edit the title, Enter saves, and Escape cancels, so `q` is text
  * there. Ctrl+C quits in every mode, and a paste goes into the title.
  *
  * @author Kevin Lee
  * @since 2026-11-28
  */
object Todo {

  /** One todo. */
  final case class Item(title: String, done: Boolean) derives Eq, Show, Hash

  /** What the keys do: browse the list, add an item, or edit the item at `index`. */
  enum Mode derives Eq, Show, Hash {
    case Browse
    case Adding
    case Editing(index: NonNegInt)
  }

  /** The model: the environment (for the border glyphs), the items, the list selection, the mode, the title being typed, and the exit
    * reason once one was asked for.
    */
  final case class State(
    env: AppEnv,
    items: Vector[Item],
    list: Selection,
    mode: Mode,
    input: TextInputState,
    exit: Option[String],
  ) derives Eq,
        Show,
        Hash

  object State {

    /** Three items, the first selected, browsing. */
    def initial(env: AppEnv): State =
      State(
        env,
        Vector(Item("Write the M3e plan", true), Item("한국어 할 일 확인", false), Item("日本語のメモ 📝", false)),
        Selection.first,
        Mode.Browse,
        TextInputState.empty,
        none[String],
      )

  }

  /** The messages: an exit request with its reason, a key, and a paste. */
  enum Msg derives Eq, Show, Hash {
    case Quit(reason: String)
    case Key(event: KeyEvent)
    case Paste(text: String)
  }

  /** The selected item's index, the provisional last (`NonNegInt.MaxValue`) clamped to the last item, `None` with no items. */
  def selectedIndex(state: State): Option[Int] =
    if (state.items.isEmpty) none[Int] else state.list.selected.map(i => math.min(i.value, state.items.length - 1))

  /** The items with the one at `index` replaced by `f` of it (nothing changes outside the range). */
  private def modified(items: Vector[Item], index: Int)(f: Item => Item): Vector[Item] =
    items.zipWithIndex.map { case (item, i) => if (i === index) f(item) else item }

  private def browse(state: State, key: KeyEvent): State = key.code match {
    case KeyCode.Up | KeyCode.Char('k') => state.copy(list = state.list.selectPrevious)
    case KeyCode.Down | KeyCode.Char('j') => state.copy(list = state.list.selectNext)
    case KeyCode.Home => state.copy(list = state.list.selectFirst)
    case KeyCode.End => state.copy(list = state.list.selectLast)
    case KeyCode.Char(' ') =>
      selectedIndex(state).fold(state)(i => state.copy(items = modified(state.items, i)(item => item.copy(done = !item.done))))
    case KeyCode.Char('a') => state.copy(mode = Mode.Adding, input = TextInputState.empty)
    case KeyCode.Char('e') =>
      selectedIndex(state)
        .flatMap(i => state.items.lift(i).map(item => (i, item)))
        .fold(state) {
          case (i, item) => state.copy(mode = Mode.Editing(NonNegInts.clamp(i.toLong)), input = TextInputState.of(item.title))
        }
    case KeyCode.Char('d') => selectedIndex(state).fold(state)(i => state.copy(items = state.items.patch(i, Nil, 1)))
    case _ => state
  }

  private def commit(state: State): State = {
    val title = state.input.value.trim
    val next  = state.mode match {
      case Mode.Adding if title.nonEmpty =>
        state.copy(items = state.items :+ Item(title, false), list = state.list.select(NonNegInts.clamp(state.items.length.toLong).some))
      case Mode.Editing(index) if title.nonEmpty && index.value < state.items.length =>
        state.copy(items = modified(state.items, index.value)(_.copy(title = title)))
      case _ => state
    }
    next.copy(mode = Mode.Browse, input = TextInputState.empty)
  }

  private def edit(state: State, key: KeyEvent): State = key.code match {
    case KeyCode.Enter => commit(state)
    case KeyCode.Escape => state.copy(mode = Mode.Browse, input = TextInputState.empty)
    case _ => state.input.onKey(key).fold(state)(input => state.copy(input = input))
  }

  private def isCtrlC(key: KeyEvent): Boolean = key.code === KeyCode.Char('c') && key.modifiers.contains(KeyModifier.Control)

  private def render(area: Rect, canvas: Canvas, state: State): State = {
    val set                           = BorderSet.forCapabilities(state.env.capabilities)
    val (header, body, field, footer) =
      Axis.of(Direction.Vertical).split4(area, Constraint.length(1), Constraint.fill(1), Constraint.length(3), Constraint.length(1))
    val done                          = state.items.count(_.done)
    Line.raw(s"stui todo - ${state.items.length.toString} items, ${done.toString} done").render(header, canvas)
    val list                          =
      ListView
        .of(state.items.map(item => ListItem.raw(s"${if (item.done) "[x]" else "[ ]"} ${item.title}")))
        .withBlock(Block.bordered.withBorderSet(set).withTitle(Line.raw(" items ")))
        .withHighlightSymbol(Line.raw("> "))
        .withHighlightStyle(Style.empty.reversed)
        .render(body, canvas, state.list)
    val (input, help)                 = state.mode match {
      case Mode.Browse =>
        Block.bordered.withBorderSet(set).render(field, canvas)
        (state.input, "a add  e edit  d delete  space toggle  q quit")
      case Mode.Adding | Mode.Editing(_) =>
        val title = if (state.mode === Mode.Adding) " new item " else " edit item "
        val typed =
          TextInput
            .default
            .withBlock(Block.bordered.withBorderSet(set).withTitle(Line.raw(title)))
            .withPlaceholder("type a title")
            .render(field, canvas, state.input)
        (typed, "Enter save  Esc cancel")
    }
    Line.raw(help).render(footer, canvas)
    state.copy(list = list, input = input)
  }

  /** The todo list as an application. */
  val app: StuiApp[State, Msg] = new StuiApp[State, Msg] {

    override def init(env: AppEnv): (State, Cmd[Msg]) = (State.initial(env), Cmd.none)

    override def onEvent(event: Event, state: State): Option[Msg] = event match {
      case Event.Key(key) if isCtrlC(key) => Msg.Quit("interrupted").some
      case Event.Key(KeyEvent(KeyCode.Char('q'), _, _)) if state.mode === Mode.Browse => Msg.Quit("quit").some
      case Event.Key(key) => Msg.Key(key).some
      case Event.Paste(text) => Msg.Paste(text).some
      case _ => none[Msg]
    }

    override def update(state: State, msg: Msg): (State, Cmd[Msg]) = msg match {
      case Msg.Quit(reason) => (state.copy(exit = reason.some), Cmd.exit)
      case Msg.Key(key) => (if (state.mode === Mode.Browse) browse(state, key) else edit(state, key), Cmd.none)
      case Msg.Paste(text) =>
        (if (state.mode === Mode.Browse) state else state.copy(input = state.input.insert(text)), Cmd.none)
    }

    override def view(state: State): View[State] = View.stateful((area, canvas, current) => render(area, canvas, current))

  }

}
