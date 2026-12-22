# Migration notes

Before 1.0, a minor release (`0.y.z` → `0.(y+1).0`) may include breaking
changes. This page lists them, followed by the main additions since 0.2.0.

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
of `None`: only the rows that changed are repainted.

### `Tree` no longer takes `unicode`

Drop the `unicode` argument from `Tree(...)`, `Tree.expandedFor`, `Tree.collapsedFor`, `Tree.leafFor` and `Tree.rowWidth`; it had no effect.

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
- Widgets and dialogs measure text in cells, not characters, and `WCWidth`
  counts more symbols and emoji as two cells, for example `✅`, `⭐` and `⚡`.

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

## How breaking changes are tracked

Breaking changes are recorded here by hand, with before / after code
where it helps. Automated binary-compatibility checks (`sbt-mima-plugin`)
are planned for after 1.0, with `1.0.0` as the baseline.

The [release notes](https://github.com/llm4s/termflow/releases) list
everything else that changed in each release.
