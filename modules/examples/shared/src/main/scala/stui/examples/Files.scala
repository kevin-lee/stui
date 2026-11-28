package stui.examples

import cats.{Eq, Hash, Show}
import cats.derived.strict.*
import cats.syntax.all.*
import stui.app.{AppEnv, Cmd, StuiApp, View}
import stui.core.buffer.Canvas
import stui.core.event.{Event, KeyCode, KeyEvent}
import stui.core.geometry.Rect
import stui.core.internal.NonNegInts
import stui.core.layout.{Axis, Constraint, Direction}
import stui.core.spi.Subscription
import stui.core.style.Style
import stui.core.text.{Line, Text}
import stui.widgets.{Block, BorderSet, ListItem, ListView, Selection}
import stui.widgets.ListView.*

import scala.util.Try

/** A two-pane file browser (M3e, issue 37): a [[ListView]] over the current directory's entries (directories first) beside a preview
  * of the selected entry - a directory's children, or a file's size. The directory listing is an effect, so it runs as a `Cmd.task`
  * over the [[Listing]] function the application is given: the platforms pass `java.nio.file` (JVM, Native) or Node's `fs`, and the
  * simulator spec passes an in-memory tree. A tree widget is phase 2, so the listing is flat. Up / `k`, Down / `j`, Home, and End
  * move, Enter / Right / `l` open a directory, Backspace / Left / `h` go to the parent (selecting the directory left), `r` reloads,
  * and `q` or Ctrl+C quit, each on a plain press ([[Keys]]). While a listing is pending (the first listing, a directory opened, the
  * parent, or a reload), the keys wait in the model, at most 256 of them with the newest dropped beyond that, and are replayed in
  * order when it arrives or fails, so the result does not depend on how keys fall into batches (decisions C6 and C8). The selection is
  * clamped to the entries in `update`. Paths are POSIX paths.
  * The listing runs synchronously when the task starts, before the batch presents, which keeps the example short: a large or remote
  * directory pauses input while it is read, and a real application would start the read on another thread or through an effect
  * runtime (design doc 8). Names are read as the platform decodes them, so on Linux a name that is not valid UTF-8 lists as `Other` on
  * Node and cannot be opened on the JVM or Native, an accepted limit of the example.
  *
  * @author Kevin Lee
  * @since 2026-11-28
  */
object Files {

  /** What a directory entry is. */
  enum EntryKind derives Eq, Show, Hash {
    case Directory
    case File
    case Other
  }

  /** One directory entry: its name, kind, and size in bytes (0 for anything but a file). */
  final case class Entry(name: String, kind: EntryKind, size: Long) derives Eq, Show, Hash

  /** Lists the directory at an absolute path, or says why it could not. */
  type Listing = String => Either[String, Vector[Entry]]

  /** A throwable's message, its class name when it has none. */
  def messageOf(error: Throwable): String = Option(error.getMessage).getOrElse(error.getClass.getName)

  /** The absolute POSIX path with empty and `.` segments dropped and `..` resolved, never above `/`. */
  def normalize(path: String): String = {
    val segments = path.split('/').toVector.filter(segment => segment.nonEmpty && segment =!= ".")
    "/" + segments
      .foldLeft(Vector.empty[String])((kept, segment) => if (segment === "..") kept.dropRight(1) else kept :+ segment)
      .mkString("/")
  }

  /** The parent directory, `None` for `/`. */
  def parentOf(path: String): Option[String] = {
    val normal = normalize(path)
    if (normal === "/") none[String] else normalize(normal + "/..").some
  }

  /** The entry `name` inside `path`. */
  def childOf(path: String, name: String): String = if (path.endsWith("/")) path + name else path + "/" + name

  /** `arg` as an absolute path: kept when it starts with `/`, otherwise inside `cwd`, then normalised. */
  def resolve(cwd: String, arg: String): String = normalize(if (arg.startsWith("/")) arg else childOf(cwd, arg))

  /** Directories first, then by name. */
  def sorted(entries: Vector[Entry]): Vector[Entry] =
    entries.sortWith { (a, b) =>
      val aDir = a.kind === EntryKind.Directory
      val bDir = b.kind === EntryKind.Directory
      if (aDir =!= bDir) aDir else a.name.compareTo(b.name) < 0
    }

  private def label(entry: Entry): String = if (entry.kind === EntryKind.Directory) entry.name + "/" else entry.name

  /** The model: the environment (for the border glyphs), the current directory, the directory the latest listing asked for, whether
    * that listing is still pending, the keys waiting for it, the entries, the selection, the preview lines, the last listing error,
    * and the exit reason once one was asked for.
    */
  final case class State(
    env: AppEnv,
    cwd: String,
    target: String,
    pending: Boolean,
    queued: Vector[KeyEvent],
    entries: Vector[Entry],
    list: Selection,
    preview: Vector[String],
    error: Option[String],
    exit: Option[String],
  ) derives Eq,
        Show,
        Hash

  /** The messages: an exit request, a key, a listing of the current directory, and a listing of the selected directory. */
  enum Msg derives Eq, Show, Hash {
    case Quit(reason: String)
    case Key(event: KeyEvent)
    case Listed(path: String, result: Either[String, Vector[Entry]])
    case Previewed(path: String, result: Either[String, Vector[Entry]])
  }

  private def run(listing: Listing, path: String): (Either[Throwable, Either[String, Vector[Entry]]] => Unit) => Subscription =
    callback => {
      callback(Try(listing(path)).toEither)
      () => ()
    }

  private def flatten(result: Either[Throwable, Either[String, Vector[Entry]]]): Either[String, Vector[Entry]] =
    result.leftMap(messageOf).flatten

  private def listCmd(listing: Listing, path: String): Cmd[Msg] =
    Cmd.task(run(listing, path))(result => Msg.Listed(path, flatten(result)))

  private def previewCmd(listing: Listing, path: String): Cmd[Msg] =
    Cmd.task(run(listing, path))(result => Msg.Previewed(path, flatten(result)))

  /** The selected entry, the provisional last (`NonNegInt.MaxValue`) meaning the last one. */
  def selected(state: State): Option[Entry] =
    if (state.entries.isEmpty) none[Entry]
    else state.list.selected.flatMap(i => state.entries.lift(math.min(i.value, state.entries.length - 1)))

  /** The preview of the selected entry: a directory is listed, a file shows its size, anything else says so. */
  private def previewed(listing: Listing, state: State): (State, Cmd[Msg]) =
    selected(state) match {
      case Some(entry) if entry.kind === EntryKind.Directory =>
        (state.copy(preview = Vector.empty[String]), previewCmd(listing, childOf(state.cwd, entry.name)))
      case Some(entry) if entry.kind === EntryKind.File =>
        (state.copy(preview = Vector(s"file, ${entry.size.toString} bytes")), Cmd.none)
      case Some(_) => (state.copy(preview = Vector("other")), Cmd.none)
      case None => (state.copy(preview = Vector.empty[String]), Cmd.none)
    }

  /** The state with `list` as the selection, clamped to the entries at once, so a move's result never depends on whether a render ran
    * between two keys.
    */
  private def selecting(state: State, list: Selection): State = {
    val moved = state.copy(list = list)
    val index = if (state.entries.isEmpty) none[Int] else list.selected.map(i => math.min(i.value, state.entries.length - 1))
    moved.copy(list = list.select(index.map(i => NonNegInts.clamp(i.toLong))))
  }

  /** The most keys kept while a listing is pending; further keys are dropped. */
  private val MaxQueued: Int = 256

  /** A key: while a listing is pending, it waits in `queued` (the newest dropped beyond [[MaxQueued]]) and is replayed once the
    * listing arrives or fails, so the result does not depend on how keys fall into batches (decisions C6 and C8). Otherwise it acts at
    * once.
    */
  private def key(listing: Listing, state: State, key: KeyEvent): (State, Cmd[Msg]) =
    if (state.pending) (if (state.queued.lengthIs >= MaxQueued) state else state.copy(queued = state.queued :+ key), Cmd.none)
    else act(listing, state, key)

  /** `state` with its queued keys replayed in order, after `first`; a replayed key that starts a listing queues the rest again. */
  private def replayed(listing: Listing, state: State, first: Cmd[Msg]): (State, Cmd[Msg]) =
    state.queued.foldLeft((state.copy(queued = Vector.empty[KeyEvent]), first)) {
      case ((current, cmd), queuedKey) =>
        key(listing, current, queuedKey) match {
          case (next, more) => (next, Cmd.batch(cmd, more))
        }
    }

  private def act(listing: Listing, state: State, key: KeyEvent): (State, Cmd[Msg]) = key.code match {
    case KeyCode.Up | KeyCode.Char('k') => previewed(listing, selecting(state, state.list.selectPrevious))
    case KeyCode.Down | KeyCode.Char('j') => previewed(listing, selecting(state, state.list.selectNext))
    case KeyCode.Home => previewed(listing, selecting(state, state.list.selectFirst))
    case KeyCode.End => previewed(listing, selecting(state, state.list.selectLast))
    case KeyCode.Enter | KeyCode.Right | KeyCode.Char('l') =>
      selected(state) match {
        case Some(entry) if entry.kind === EntryKind.Directory =>
          val child = childOf(state.cwd, entry.name)
          (state.copy(target = child, pending = true), listCmd(listing, child))
        case _ => (state, Cmd.none)
      }
    case KeyCode.Backspace | KeyCode.Left | KeyCode.Char('h') =>
      parentOf(state.target).fold((state, Cmd.none: Cmd[Msg]))(parent =>
        (state.copy(target = parent, pending = true), listCmd(listing, parent))
      )
    case KeyCode.Char('r') => (state.copy(pending = true), listCmd(listing, state.target))
    case _ => (state, Cmd.none)
  }

  private def render(area: Rect, canvas: Canvas, state: State): State = {
    val set                    = BorderSet.forCapabilities(state.env.capabilities)
    val (header, body, footer) =
      Axis.of(Direction.Vertical).split3(area, Constraint.length(1), Constraint.fill(1), Constraint.length(1))
    val (left, right)          = Axis.of(Direction.Horizontal).split2(body, Constraint.fill(1), Constraint.fill(1))
    Line.raw(s"stui files - ${state.cwd}").render(header, canvas)
    val list                   =
      ListView
        .of(state.entries.map(entry => ListItem.raw(label(entry))))
        .withBlock(Block.bordered.withBorderSet(set).withTitle(Line.raw(" entries ")))
        .withHighlightSymbol(Line.raw("> "))
        .withHighlightStyle(Style.empty.reversed)
        .render(left, canvas, state.list)
    val previewBlock           = Block.bordered.withBorderSet(set).withTitle(Line.raw(" preview "))
    previewBlock.render(right, canvas)
    Text.of(state.preview.map(Line.raw)*).render(previewBlock.inner(right), canvas)
    Line.raw(state.error.getOrElse("Enter open  Backspace up  r reload  q quit")).render(footer, canvas)
    state.copy(list = list)
  }

  /** The file browser over `listing`, starting in the absolute directory `root`. */
  def app(root: String, listing: Listing): StuiApp[State, Msg] = new StuiApp[State, Msg] {

    override def init(env: AppEnv): (State, Cmd[Msg]) =
      (
        State(
          env,
          root,
          root,
          true,
          Vector.empty[KeyEvent],
          Vector.empty[Entry],
          Selection.first,
          Vector.empty[String],
          none[String],
          none[String],
        ),
        listCmd(listing, root),
      )

    override def onEvent(event: Event, state: State): Option[Msg] = event match {
      case Event.Key(key) if Keys.isControl(key, 'c') => Msg.Quit("interrupted").some
      case Event.Key(key) if Keys.isPlainPress(key) && key.code === KeyCode.Char('q') => Msg.Quit("quit").some
      case Event.Key(key) if Keys.isPlainPress(key) => Msg.Key(key).some
      case _ => none[Msg]
    }

    override def update(state: State, msg: Msg): (State, Cmd[Msg]) = msg match {
      case Msg.Quit(reason) => (state.copy(exit = reason.some), Cmd.exit)
      case Msg.Key(event) => key(listing, state, event)
      /* only the pending listing of the latest target is shown, any other listing is dropped (decisions C4 and C8) */
      case Msg.Listed(path, _) if !state.pending || path =!= state.target => (state, Cmd.none)
      case Msg.Listed(path, Right(entries)) =>
        val listed = sorted(entries)
        /* a new listing of the current directory (a reload) keeps the selected entry by name, a listing of an ancestor of the current
         * directory selects the child on the way down to it (the directory left), anything else starts at the first entry */
        val prefix = if (path.endsWith("/")) path else path + "/"
        val keep   =
          if (path === state.cwd) selected(state).map(_.name)
          else if (state.cwd.startsWith(prefix)) state.cwd.stripPrefix(prefix).split('/').headOption
          else none[String]
        val start  =
          keep
            .map(name => listed.indexWhere(_.name === name))
            .filter(_ >= 0)
            .fold(Selection.first)(i => Selection.at(NonNegInts.clamp(i.toLong)))
        previewed(listing, state.copy(cwd = path, pending = false, entries = listed, list = start, error = none[String])) match {
          case (shown, preview) => replayed(listing, shown, preview)
        }
      /* a failed listing keeps the current directory, which becomes the target again */
      case Msg.Listed(_, Left(message)) =>
        replayed(listing, state.copy(error = message.some, target = state.cwd, pending = false), Cmd.none)
      case Msg.Previewed(path, result) =>
        val current = selected(state).map(entry => childOf(state.cwd, entry.name))
        if (current.exists(_ === path)) (state.copy(preview = result.fold(Vector(_), entries => sorted(entries).map(label))), Cmd.none)
        else (state, Cmd.none)
    }

    override def view(state: State): View[State] = View.stateful((area, canvas, current) => render(area, canvas, current))

  }

}
