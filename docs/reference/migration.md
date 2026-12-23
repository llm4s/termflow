# Migration notes

Before 1.0, a minor release (`0.y.z` → `0.(y+1).0`) may include breaking
changes. This page lists them, followed by the main additions since 0.2.0.

## From 0.5.x to 0.6.0

### Drawing nodes have a `semantic` field

`TextNode`, `BoxNode` and `InputNode` have a new last field, `semantic`. It
describes what the node means and does not change the screen. It defaults to
`None`, so code that creates nodes still compiles. A pattern that lists every
field needs one more `_`:

```scala
// Before
node match
  case TextNode(x, y, txt)                                     => ...
  case BoxNode(x, y, w, h, children, style, chars)             => ...
  case InputNode(x, y, prompt, style, cursor, width, prefix)   => ...

// After
node match
  case TextNode(x, y, txt, _)                                   => ...
  case BoxNode(x, y, w, h, children, style, chars, _)           => ...
  case InputNode(x, y, prompt, style, cursor, width, prefix, _) => ...
```

A type pattern such as `case t: TextNode => t.txt` does not break when a field
is added.

If you rebuild a node, use `copy`, or pass `semantic` on, so that it is not
lost. A test that compares a whole widget node with `==` must now expect the
`semantic` too.

`Role` and `Semantic` are new names in `termflow.tui`. If a wildcard import now
clashes with a type of your own, import yours by name.

### Tests can find elements by role and label

`TuiTestDriver` has `find`, `findAll`, `focused` and `semantics`. See the
[testing guide](../guide/testing.md#finding-elements-by-role-and-label).

### `MultiLineInput.render` takes `focused`

This is an addition: a new last parameter, `true` by default, so existing
calls draw the same. Pass `false` when another element has the focus. The
editor then draws no cursor and reports that it is not focused.

### `Tree` can scroll

This is an addition: `Tree` and `Tree.hitTest` take `height` and
`scrollOffset`, and `Tree.scrollToSelected` keeps the selected row visible.
Existing calls still draw every row. See the
[widget guide](../guide/widgets.md#tree).

### `Sub.Every` skips ticks that `update` cannot keep up with

A timer now skips a tick while its previous one is still waiting for `update`.
Before, the ticks piled up and key presses waited behind them. Nothing changes
while `update` keeps up. If your app counts ticks to measure time, read
`ctx.clock.instant()` instead.

### More characters have the width that terminals give them

`WCWidth` now takes its widths from the Unicode 18.0.0 data files, so some
text measures differently:

- Combining marks of all scripts take no cell. Before, the marks of Hebrew,
  Arabic, Thai, Devanagari and many other scripts took one each. Direction
  marks and other invisible format characters, and the vowels and final
  consonants of decomposed Hangul, also take none now.
- A symbol followed by U+FE0F, which asks for its emoji form, takes two
  cells. `❤️`, `⚠️` and keycaps such as `1️⃣` took one before. Older terminals
  draw these one cell wide. There you may see a gap after the symbol, or the
  text after it shifted. For a symbol in an aligned row, a wide one such as
  `✅` or `💻` is safer.
- Without U+FE0F, pictographs that Unicode does not class as wide take one
  cell instead of two, for example `🖥`, `🛠`, `🗑` and `🌡`.
- The circled numbers `㉈` to `㉏` take one cell instead of two.
- Tangut, Nushu, Khitan, Jurchen and historic kana take two cells instead of one.

Goldens and fixed column positions that contain these characters change.
Remove any padding you added to correct the old widths.

### `OverlayPosition.Anchored` is a new case

It places an overlay [beside something](../guide/screen-layer.md#overlays). If
you match on every `OverlayPosition`, add this case, or call
`OverlayPosition.resolve` instead.

### The terminal cursor is hidden when a frame has none

A frame has a cursor when `RootNode.input`, or the `input` of an overlay, is
set. Without one, the terminal's own cursor is now hidden. Before, it stayed
visible where the last drawing ended. `TextField` and `MultiLineInput` draw a
cursor of their own, so they look the same as before.

### Exceptions in subscription callbacks are shown

If the function you pass to `Sub.Every`, `Sub.InputKey` or
`Sub.TerminalResize` throws, the error banner appears and the subscription
goes on. Before, the timer or the keyboard stopped for good. A key function
that throws no longer reaches `onError`, which is for read failures only.

### Ended subscriptions are dropped

`registerSub` now cancels and forgets subscriptions whose `isActive` is false.
If you write your own `Sub`, return `true` from `isActive` for as long as it
runs, and allow `cancel` to be called twice.

### `FileHistoryStore` creates private files

On POSIX file systems, a new history file has permissions `rw-------`. A file
that already exists keeps its permissions, so you may want to change them.

### `AnsiRenderer.buildFrame` takes a maximum size

This is an addition: `maxWidth` and `maxHeight` have no limit by default. If
you call it for a real terminal, pass the terminal size, so that a very long
text does not make a very large frame.

### Unused names removed

The `EventSource` trait is gone; implement `Sub` instead. `AsciiControl` keeps
only `ESC`, `O` and `[`; for the others, use the number.

## From 0.4.0 to 0.5.0

### `AnsiRenderer` patch methods removed

`AnsiRenderer.render`, `renderInputOnly`, `renderPatch` and `inputPatch`
are gone. They were a second drawing path that the runtime did not use.
Apps that run through `TuiRuntime` are not affected. If you called them
directly, build a frame and diff it:

```scala
// Before
val ansi = AnsiRenderer.renderPatch(root, depth, extendedStyles)

// After
val frame = AnsiRenderer.buildFrame(root)
val ansi  = AnsiRenderer.diff(None, frame, depth, extendedStyles).ansi
```

`render(root)` also wrote the result to the terminal; do that with
`terminal.write(ansi)`, taking `depth` and `extendedStyles` from
`terminal.capabilities.colorDepth` and
`terminal.capabilities.extendedStyles`. In place of `renderInputOnly` and
`inputPatch`, keep the last frame and pass `Some(previousFrame)` instead
of `None`: only the cells that changed are redrawn.

### `Tree` no longer takes `unicode`

Drop the `unicode` argument from `Tree(...)`, `Tree.expandedFor`, `Tree.collapsedFor`, `Tree.leafFor` and `Tree.rowWidth`; it had no effect.

### `InputKey.Supplementary` is a new case

Emoji and other characters outside the BMP arrive as one
`InputKey.Supplementary(codePoint)`. `TextField`, `MultiLineInput` and
`Prompt` insert them. If you handle keys yourself, add a case, and use
`Character.toChars(codePoint)` to get the text.

### `RenderCell` and `TermFlowConfig` have new fields

`RenderCell` gained `glyph`, and `TermFlowConfig` gained `accessibility` and
`mouse`. All have defaults, so only patterns such as `RenderCell(ch, style, width)`
need changing. `ch` holds just the first UTF-16 unit of an emoji: read
`cell.renderedGlyph` for the full text of a cell.

### `Ctrl+C` is a key, not a signal

`Ctrl+C` now arrives as `InputKey.Ctrl('C')` and no longer raises SIGINT,
so your app must handle it or the user can't quit with it. `Keymap.quit`
and `Prompt.handleKey` already do. If you match keys yourself, add a case:

```scala
case KeyDecoder.InputKey.Ctrl('C') => Tui(model, Cmd.Exit)
```

`Ctrl+Z` and `Ctrl+\` are plain keys too, so they no longer suspend or
kill the app. See the
[clean-shutdown cookbook](../cookbook/clean-shutdown.md).

### Non-ASCII characters arrive as `CharKey`

A typed `é` or `漢` is now `InputKey.CharKey`; it used to be
`InputKey.Unknown`. Check any handler that assumes `CharKey` is ASCII.

### Inputs accept pasted text

`TextField`, `MultiLineInput` and `Prompt.handleKey` now insert
`InputKey.Paste` at the cursor; they used to ignore it. If you insert pasted
text yourself, stop, or it appears twice. `TextField` and `Prompt` keep only
the first line.

### `TextField` moves by whole characters

The arrow keys, `Backspace` and `Delete` treat an emoji or a letter with
combining marks as one character, so `cursor`, still a UTF-16 offset, can
change by more than one.

### An exception in `update` or `view` no longer ends the app

The runtime shows it as an error banner and carries on. After a failed
`update` the model is unchanged; after a failed `view` the frame is empty.
If you relied on the crash, catch the exception in `update` and return
`Cmd.Exit`.

### The screen is no longer cleared between frames

`SimpleANSIRenderer` clears the screen only for the first frame and after a
resize, and otherwise writes only the cells that changed. Text that your app
or a library prints to stdout or stderr while the app runs therefore stays on
screen until those cells change, so send it to a file instead.

### A tab takes four cells

A tab in a `TextNode`, an `InputNode` or a widget's text used to count
as no cells. It is now drawn as four spaces, and `WCWidth.stringWidth`,
`clipToCells`, `fitToCells` and `charIndexAtCell` count it as four cells
instead of none. `WCWidth.codePointWidth('\t')` is still `-1`. If you
replaced tabs yourself before drawing, you no longer need to.

### Control characters are not drawn

The renderer now removes control characters from the text of nodes and
inputs, so an escape sequence such as `\u001b[31m` inside a `Text` no longer
reaches the terminal. Use `Style` for colours and attributes.

### The cursor and selection use `reverse`

The text cursor of `TextField` and `MultiLineInput`, the selected `Table`
row and the focused `Select` header now have `reverse = true` with
`fg = theme.primary` and `bg = theme.background`, so they also show without
colour. A test that looks for `bg == theme.primary` on those cells should
check `reverse` instead.

### Text and inputs can measure wider

- `Layout` counts the cursor cell of an `InputNode` without a `lineWidth`,
  so it is one cell wider and the next node in a `Row` moves right.
- A dialog whose width comes from its title is one column wider.
- Layouts, widgets and dialogs measure text in cells, not characters, and
  `WCWidth` counts more symbols and emoji as two cells, for example `✅`, `⭐`
  and `⚡`.

### `Layout.Border` insets the top and bottom

With a left or right zone present, the top and bottom zones now span only
the columns between them, not the full width, and the measured width grows
to fit. For a full-width header, put it above the `Border` in a `Column`.

### `SplitPane` sizes and drag ratio

The two panes no longer add up to more than the space given, so in a very
small region the second pane can have size 0. Dragging the divider is now
symmetric, so `handleMouse` returns a slightly different `splitRatio` for the
same pointer position.

### Custom backends: `onResize` has more than one listener

The runtime now calls `TerminalBackend.onResize` itself, next to any
`Sub.TerminalResize` in the app. A backend that overrides it should keep
every listener, and the function it returns should remove only that one.

### Two quick `Escape` presses are two keys

They arrive as two `InputKey.Escape`, no longer as one `Escape` with Alt.
`ESC ESC` before an arrow or another sequence key is that key with Alt.

### `LogView` scroll direction

`LogView` itself has not changed: `scrollOffset` 0 shows the newest rows and
a larger offset shows older ones. The old cookbook recipes had it reversed,
so if you copied one, start at 0 and subtract the result of
`LogView.scrollDelta`. See the
[streaming-output cookbook](../cookbook/streaming-output.md).

### `FileHistoryStore` limits its file

`load` now cuts a file with more than ten times `maxEntries` lines down to
the last `maxEntries` (on POSIX file systems), so keep a copy if you need
the full history. A line break inside an entry is stored as a space.

### Timers in tests use virtual time

`TuiTestDriver.advanceTime` is new and drives `Sub.Every`, one tick at a
time: `update` runs for each tick before the next one fires. (Snapshot builds
of 0.5.0 fired every due tick first.) Timers of an app wrapped with
`Devtools.wrap` no longer run in real time under the driver, so a test that
waited for them should call `advanceTime`. If you wrap a `RuntimeCtx`
yourself, forward `clock` to get the same.

### Goldens contain whole glyphs

`GoldenFrame` now writes the full text of each cell, so goldens with emoji
or combining marks change. Check them and run once with `UPDATE_GOLDENS=1`.

### The framework log holds stack traces

Exceptions from `update`, `view` and async commands are now logged with
their stack trace. At start-up, a log above 5 MB is moved to `<name>.1`,
replacing the earlier one.

## What's new since 0.2.0

### Recoverable error overlay

`Cmd.TermFlowErrorCmd(err: TermFlowError)` raises a transient red
banner above the next frame and clears it on the following render —
the runtime keeps looping. See
[the app-layer guide](../guide/app-layer.md#how-errors-reach-the-user)
for the rendered shape and the testkit hook
(`TuiTestDriver.observedErrors`).

`Cmd.asyncResult(task, onSuccess, onError, onEnqueue)` is the
preferred bridge for fallible async work — it folds an
`AsyncResult[A]` (i.e. `Future[Result[A]]`) into the runtime,
routing `Right(a)` through `onSuccess` and `Left(err)` through
`onError`. `Future` failures themselves still surface via
`TermFlowErrorCmd` automatically.

### Notifications

Two new commands plus matching capability detection:

- `Cmd.RequestAttention` — ring the bell or pop the terminal's
  attention indicator.
- `Cmd.Notify(title, body)` — desktop notification on iTerm2 / kitty /
  GNOME Terminal (VTE), with BEL fallback.

`Capabilities` gained a `notifications: NotificationKind` field
(`Disabled | BellOnly | ITerm2 | Kitty | Vte`). The full pattern is
documented in the
[notifications cookbook](../cookbook/notifications.md).
Override the protocol via `TERMFLOW_NOTIFICATIONS=off|bell|auto`.

### Layout: Grid, Border, budgeted resolve

`Layout.Grid(columns, rowGap, colGap, cells)` and
`Layout.Border(top, left, center, right, bottom, gap)` join the
existing `Row` / `Column` / `Fill` / `Zone` cases. `GridCell`
expresses row / column spans. Both flow through `Layout.resolveTo` so
the renderer reflows them on resize.

`Layout.toBudgetedRootNode(width, height, input)` is the new deferred
sibling to the eager `toRootNode` — it puts the layout into
`RootNode.layout` so the renderer resolves it against the actual
frame budget at render time. This is the right form for full-screen
apps and any layout containing `Fill` / `Grid` / `Border`. See the
[full-screen-layout cookbook](../cookbook/full-screen-layout.md) for
the eager-vs-deferred trade-off.

### Mouse-wheel scrollback

`LogView.scrollDelta(event, viewport, ticksPerDetent)` plus
`LogView.Viewport(at, width, height)` map a `MouseEvent.Scroll` onto
a clamp-friendly scroll delta when the wheel lands inside the
viewport, returning `None` for outside-the-rect or non-scroll events.
Wired into the `chatDemo` sample; covered in the
[streaming-output cookbook](../cookbook/streaming-output.md).

### Reduced-motion flag

`TermFlowConfig.accessibility.reducedMotion` (resolved from the
`TERMFLOW_REDUCED_MOTION` env var or HOCON
`termflow.accessibility.reduced-motion`) lets apps suppress cosmetic
animation. `Spinner` accepts a `reducedMotion: Boolean` parameter that
pins it to `frames(0)` when true; apps can read the flag for their
own animation budgets. See the
[accessibility guide](../guide/accessibility.md).

### Mouse setting

`termflow.mouse.enabled = false`, or `TERMFLOW_MOUSE=0`, leaves the mouse to
the terminal, so users can select text with a plain drag. The default is
unchanged. See the
[terminal guide](../guide/terminal-layer.md#turning-the-mouse-off).

### Clock and virtual time

`RuntimeCtx.clock` gives the current time and schedules `Sub.Every`. It is
`SystemClock` in production and a `ManualClock` in the testkit, moved by
`TuiTestDriver.advanceTime`. See the
[testing guide](../guide/testing.md#driving-subevery-with-virtual-time).

### Submit key for `MultiLineInput`

`MultiLineInput.handleKey(state, key, submitKey)(toMsg)` sends the text as a
message and clears the editor when `submitKey` is pressed.

## How breaking changes are tracked

Breaking changes are recorded here by hand, with before / after code
where it helps. Automated binary-compatibility checks (`sbt-mima-plugin`)
are planned for after 1.0, with `1.0.0` as the baseline.

The [release notes](https://github.com/llm4s/termflow/releases) list
everything else that changed in each release.
