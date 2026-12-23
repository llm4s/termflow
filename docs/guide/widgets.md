# Widgets

`termflow-widgets` ships a catalogue of reusable components. Every
widget is built on top of `termflow-screen` and `termflow-app`,
follows the same `(State, handleKey, view)` shape, and takes a
`given Theme` so it picks up your colour scheme.

```scala
libraryDependencies += "org.llm4s" %% "termflow-widgets" % "0.5.0"
```

The umbrella `termflow` artefact already depends on this module —
most apps don't need to depend on it directly.

> Every widget except `ContextMenu`, which the editor sample shows, is
> exercised by the
> [showcase app](https://github.com/llm4s/termflow/blob/main/modules/termflow-sample/src/main/scala/termflow/apps/showcase/Stage1ShowcaseApp.scala).
> Run `sbt showcase` to see them rendered side-by-side.

## The widget protocol

Most widgets follow a three-piece pattern:

1. **`State`** — the widget's data (cursor positions, scroll offsets,
   selected index). You store this on your model.
2. **`handleKey(state, key)(...)`** — pure function from a key to the
   next state, optionally producing a `Msg` (e.g. on Enter).
3. **`view(state, …, focused: Boolean)`** (`render` in `MultiLineInput`) — pure function from
   state to `VNode` or `List[VNode]`. The `focused` flag controls
   which highlight to use.

Stateless widgets (`Button`, `RadioGroup`, `ProgressBar`, `Spinner`,
`StatusBar`, `Separator`) skip step 2 — they only render.

## Roles, labels and state

Some widgets also describe themselves with a `Semantic`: a role, a label and
their state. It is not drawn. Tests use it to
[find elements](testing.md#finding-elements-by-role-and-label).

| Widget | Role | What it reports |
| --- | --- | --- |
| `Button` | `Button` | label, focused |
| `CheckBox` | `CheckBox` | label, focused, checked |
| `TextField` | `TextField` | value, focused |
| `MultiLineInput` | `TextField` | value, focused |
| `ListView` | `List` | focused |
| a row of `ListView` | `ListItem` | label, selected, position |
| `ContextMenu` | `Menu` | focused |
| an item of `ContextMenu` | `MenuItem` | label, selected, position |
| `Dialogs.*`, `KeymapHelp` | `Dialog` | title as label, message or path as value, and its fields, lists and buttons |

The other widgets do not describe themselves yet.

`Form.column` gives a field the label of its row, exactly as written, so the
row `"Name:"` holds the field `"Name:"`. Outside a form, name a field or a list
with `labelled`:

```scala
TextField.view(query, focused = true).labelled("Search")
```

Give your own nodes a `Semantic` in the same way as the widgets do:

```scala
TextNode(1.x, 1.y, List("<Save>".text), semantic = Some(Semantic(Role.Button, "Save")))
```

If one node draws several elements, list them in `children`. If the screen hides
a text, such as a password, never put the real text in `value`. `TextField`
reports the text it is given, so give it the masked text.

## Inputs

### TextField

Single-line text input. Handles cursor, paste, grapheme-aware
backspace.

```scala
import termflow.tui.widgets.TextField

val initial = TextField.State.withPlaceholder("alice@example.com")
val (next, _) = TextField.handleKey[Msg](initial, key)(_ => None)
val node = TextField.view(next, lineWidth = 28, focused = true)
```

Placeholder text renders dim+italic until the user types.

### MultiLineInput

Multi-line editor. Cursor row uses reverse-video (TextField-style) so
it embeds cleanly in any layout. Tab inserts a literal `\t`, drawn as
four spaces.
Grapheme-aware navigation across all four arrows, Backspace, Delete.
`render` returns one node per visible row.

```scala
val state = MultiLineInput.State(lines = Vector("hello", "world"))
val (next, _) = MultiLineInput.handleKey[Msg](state, key)
val nodes = MultiLineInput.render(next, width = 60, height = 12, focused = true)
```

### Button

Inline `[ Label ]`. Focus = primary colour and bold. Stateless —
`Button(label, focused)` returns a `VNode` directly.

```scala
widgets.Button(label = "Submit", focused = focusManager.isFocused(SubmitId))
```

### CheckBox / RadioGroup

```scala
widgets.CheckBox(label = "Remember me", checked = true, focused = true)

widgets.RadioGroup(
  options       = Vector("Free", "Pro", "Enterprise"),
  selectedIndex = 1,
  focusedIndex  = 1,
  at            = Coord(4.x, 8.y)
)
```

`RadioGroup` returns `List[VNode]`, one per option. Use `Layout.Column`
or absolute coordinates if you want different placement.

Glyphs are ☐/☒ and ○/◉. For terminals without Unicode, pass
`unicode = false` to get `[ ]/[x]` and `( )/(*)`.

### Select / Autocomplete

`Select` is a dropdown: Enter, Space or `↓` opens it, Enter or Space
picks an item and closes it, and Esc closes it. `Autocomplete` is the open-state variant: a
filterable list always visible underneath an input.

```scala
val acState = Autocomplete.State.of(Vector("apple", "banana", "cherry"))
val r       = Autocomplete.handleKey(acState, key)
val nodes   = Autocomplete.view(r.state, width = 16, maxVisible = 6, focused = true)
```

Both scroll so that the selected row stays visible. `Autocomplete` also
keeps `selectedIdx` inside the filtered range.

### Prompt

Strictly speaking `Prompt` is in `termflow-app`, not `widgets`, but
it's the workhorse for REPL-style apps — see the
[Counter tutorial](../tut/02-counter.md) for the full integration.

## Data display

### ListView

Scrollable, selectable list. `▸ ` cursor when focused, no
selection mark when blurred.

```scala
val state = ListView.State.of(Vector("apple", "banana", "cherry"), visibleRows = 8)
val (next, _) = ListView.handleKey[String, Msg](state, key)(_ => None)
val node = ListView.view(next, lineWidth = 24, focused = true)
```

### Table

Selectable rows + columns with `Table.Align.Left | Right | Center`.

```scala
case class Player(name: String, score: Int)

val cols = Vector(
  Table.Column[Player]("Name",  width = 20, render = _.name),
  Table.Column[Player]("Score", width = 8, align = Table.Align.Right, render = _.score.toString)
)
val state = Table.State.of(cols, rows = Vector(Player("alice", 42)), visibleRows = 8)
val node  = Table.view(state, focused = true)
```

### Tree

Recursive collapsible tree. Stateless — the app owns `expanded:
Set[Id]` and `selectedIndex: Int`; the renderer takes a typeclass
`Children[A, Id]` describing how to traverse your data structure.

- Expanded glyph: `[-] `
- Collapsed glyph: `[+] `
- Leaf glyph: `    ` (four spaces)

```scala
case class Node(name: String, kids: Vector[Node])
given widgets.Tree.Children[Node, String] with
  def id(n: Node):   String        = n.name
  def kids(n: Node): Vector[Node]  = n.kids

val nodes = widgets.Tree(
  roots         = Vector(Node("src", Vector(Node("Main.scala", Vector.empty)))),
  expanded      = Set("src"),
  selectedIndex = 0,
  render        = _.name,
  at            = Coord(2.x, 2.y)
)

// Mouse: distinguish chevron clicks from label clicks
val rows = widgets.Tree.visibleRows(roots, expanded)
widgets.Tree.hitTest(rows, at = Coord(2.x, 2.y), indentWidth = 2, col, row) match
  case Some(widgets.Tree.HitResult.Chevron(idx)) => /* toggle expansion */
  case Some(widgets.Tree.HitResult.Label(idx))   => /* select */
  case None                                      => /* miss */
```

By default `Tree` draws every row. For a tree that can be taller than the
screen, pass `height`, and keep a `scrollOffset` in the model. Update it
whenever the selection, the expanded set or the height changes:

```scala
// In update
val rows   = widgets.Tree.visibleRows(roots, m.expanded)
val offset = widgets.Tree.scrollToSelected(m.scrollOffset, m.selected, height = 20, rows.size)

// In view
widgets.Tree(roots, m.expanded, m.selected, _.name, height = 20, scrollOffset = m.scrollOffset)
```

Pass the same `height` and `scrollOffset` to `hitTest`. The index it returns
counts from the first row of the tree, not of the window.

### LogView

Stateless line-buffer viewer. The app owns the `Vector[String]`
buffer and the current `scrollOffset`; `LogView` wraps and clips
into the requested viewport.

```scala
val node = widgets.LogView(
  lines        = m.logBuffer,            // Seq[String]
  width        = 80,
  height       = 16,
  scrollOffset = m.scrollOffset,
  wrap         = true
)
```

`scrollOffset` counts display rows up from the newest one: `0` shows
the tail, and `LogView.maxScroll(lines, width, height, wrap)`, the
oldest text. Clamp the offset to that range when the user scrolls.
`LogView.scrollDelta` is negative for a wheel turned up, so subtract it
from the offset.

For a Claude-Code / Cursor-style transcript with a fixed bottom prompt
and auto-tail behaviour, see the [rolling console
recipe](../cookbook/rolling-console.md).

## Layout

### Tabs

Stateless tab-header renderer — the app owns the active and focused
indices and handles tab-switching keys itself.

```scala
val node = widgets.Tabs(
  labels       = Seq("Inputs", "Data", "Layout"),
  activeIndex  = m.activeTab,
  focusedIndex = if m.headerFocused then m.activeTab else -1,
  at           = Coord(2.x, 1.y),
  separator    = " │ "
)
```

### SplitPane

Horizontal or vertical split. `handleMouse` resizes it when the user drags
the divider. For the keyboard, bind keys that change `splitRatio` yourself.

```scala
val ds = SplitPane.DragState(splitRatio = 0.5, dragging = false)
val ds2 = SplitPane.handleMouse(
  state = ds, event = mouseEvent,
  direction = SplitPane.Direction.Vertical, width = 80, height = 24,
  at = Coord(1.x, 1.y), gap = 1
)
```

### Separator

```scala
widgets.Separator.horizontal(width = 60, at = Coord(1.x, 5.y), title = "Section")
widgets.Separator.vertical(height = 12, at = Coord(40.x, 1.y))
```

### ScrollBar

Visual thumb track. Use alongside `ListView`, `Table`, or
`MultiLineInput` when content exceeds the visible area.

```scala
val sb = ScrollBar.State(offset = 0, visible = 12, total = 60)
val nodes = ScrollBar(sb, length = 12, at = Coord(80.x, 2.y))   // Nil when everything fits
```

## Feedback

### ProgressBar

```scala
widgets.ProgressBar(value = 0.6, width = 40, at = Coord(2.x, 5.y))
```

`█` filled, `░` empty, then the percentage unless `showPercent = false`.

### Spinner

```scala
val frames = Spinner.Braille  // or .Line, .Dots
val node   = Spinner(frames, frame = tickIndex)
```

Stateless — you advance `tickIndex` on each `Sub.Every` tick. See the
[async tutorial](../tut/03-async.md) for the full pattern.

### StatusBar

3-column header/footer in inverse video.

```scala
widgets.StatusBar(
  width  = 80,
  left   = " ▌ TermFlow ",
  center = " connected ",
  right  = "  q quit "
)
```

### MenuBar

Top-of-screen menu bar with dropdown items.

```scala
val state = widgets.MenuBar.State(
  menus = Vector(
    widgets.MenuBar.Menu("File", items = Vector("Open…", "Save", "Quit")),
    widgets.MenuBar.Menu("Edit", items = Vector("Undo", "Redo"))
  )
)
val widgets.MenuBar.KeyResult(next, picked) = widgets.MenuBar.handleKey(state, key)
val nodes = widgets.MenuBar(next, at = Coord(1.x, 1.y), focused = true)
```

`KeyResult.picked: Option[(menuIdx, itemIdx)]` is `Some(...)` only on
the keystroke that committed a selection — fold it into your domain
`Msg` and dispatch.

### ContextMenu

A menu that opens beside a clicked cell or another element. Keep an
`Option[ContextMenu.State]` in your model. While it is defined, send every key
and mouse event to the menu:

```scala
// Open on a right-click. The anchor is what the menu opens beside.
case Mouse(MouseEvent.Press(MouseButton.Right, col, row, _)) =>
  val menu = ContextMenu.State.of(Vector("Copy", "Paste"), anchor = Rect(col, row, 1, 1))
  m.copy(menu = Some(menu)).tui

// While it is open:
val result = key match
  case Mouse(event) => ContextMenu.handleMouse(menu, event, rootWidth = m.width, rootHeight = m.height)
  case _            => ContextMenu.handleKey(menu, key)

result match
  case ContextMenu.Result.Open(next)    => m.copy(menu = Some(next)).tui
  case ContextMenu.Result.Picked(index) => runItem(m.copy(menu = None), index)
  case ContextMenu.Result.Dismissed     => m.copy(menu = None).tui

// In view:
RootNode(m.width, m.height, children, input = None, overlays = m.menu.map(ContextMenu.view(_)).toList)
```

- **Keys:** `↑`, `↓`, `Home` and `End` move, Enter or Space picks, Esc
  dismisses.
- **Mouse:** a left press on an item picks it. A press outside the menu
  dismisses it. The border does nothing.
- **Size:** `rootWidth` and `rootHeight` must be the size of the `RootNode`,
  or clicks near the screen edges miss.
- **Focus:** leave your `FocusManager` alone when the menu opens. The same
  element then has the focus when the menu closes. The library does not see
  focus changes, so they do not close the menu.
- **Keyboard:** some terminals keep the right-click for their own menu, so
  always bind a key that opens the menu too.
- **Long menus:** more than 10 items scroll. Change this with `visibleRows`.

The menu opens below its anchor, or above it when there is no room. See
[Overlays](screen-layer.md#overlays) for the exact rules, and for tooltips and
other small popups. The
[editor sample](https://github.com/llm4s/termflow/blob/main/modules/termflow-sample/src/main/scala/termflow/apps/editor/EditorApp.scala)
has a complete example: run `sbt editorDemo` and press F3.

## Form

The composite `Form.column` helper renders multi-row forms with
labels, focus-aware widgets, and inline validation. The
[forms tutorial](../tut/04-forms-and-dialogs.md#8-building-forms-with-widgetsformcolumn)
walks through it end-to-end.

```scala
widgets.Form.column(
  rows         = Vector(
    Form.Row(NameId,  "Name:",  focused => TextField.view(name,  lineWidth = 28, focused = focused)),
    Form.Row(EmailId, "Email:", focused => TextField.view(email, lineWidth = 28, focused = focused))
  ),
  focusManager = fm,
  at           = Coord(2.x, 4.y),
  labelWidth   = 8,
  gap          = 1,
  errors       = Map("wiz-email" -> "Email must contain '@'")
)
```

## Coverage

The complete file list is checked by
[`scripts/check_widget_docs.sh`](https://github.com/llm4s/termflow/blob/main/scripts/check_widget_docs.sh)
in CI: any new file under
`modules/termflow-widgets/src/main/scala/termflow/tui/widgets/` that
isn't mentioned in this guide will fail the build.

For full per-widget API, see the [Scaladoc](../reference/api.md).
