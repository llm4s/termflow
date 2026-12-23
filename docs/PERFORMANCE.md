# Performance

How to find out why a TermFlow app is slow, and the usual causes.

## What a frame costs

After it has handled a message, the runtime draws a frame:

1. `view` builds the tree of nodes.
2. The renderer resolves the layout and draws the nodes into a new grid of cells.
3. It compares every cell with the previous frame.
4. It writes the difference to the terminal.

Steps 1 to 3 run for every frame, even if nothing on the screen changed. Only
step 4 gets cheaper when little changed.

The runtime draws at most 60 frames per second, so a frame has about 16 ms.
Messages that arrive in between are handled together and share one frame. In
the [baselines](#benchmark-baselines) below, building and comparing a whole
200x50 frame took 0.2 ms. If your app is slow, look at its own `update` and
`view` first.

## Measure the output: render metrics

Set an environment variable and run your app:

```bash
export TERMFLOW_RENDER_METRICS=true
export TERMFLOW_LOG_PATH=/tmp/my-app.log   # default: ~/.termflow/termflow.log
```

You can also set `termflow.metrics.enabled = true` in `application.conf`, or
pass `MetricsConfig(enabled = true)` in the config you give to
`TuiRuntime.run`. When the app exits through `Cmd.Exit`, it adds one line to
the log:

```text
[termflow-metrics] frames=99 changedCells=109 bytes=1522 coalescedFrames=1 coalescedCommands=1
```

| Field | Meaning |
|---|---|
| `frames` | Frames drawn, including those that changed nothing |
| `changedCells` | Cells that differ from the frame before, added up |
| `bytes` | Bytes written to the terminal for all frames |
| `coalescedFrames` | Frames that included more commands waiting in the queue |
| `coalescedCommands` | Those extra commands. One message can count twice: once for itself and once for the `Cmd` that `update` returned, unless that is `Cmd.NoCmd` |

What to look for:

- **Many frames, few changed cells:** the app redraws when nothing happened.
  See [timers](#timers-that-tick-too-often).
- **Many bytes per changed cell:** whole rows or whole screens are rewritten.
  See [symbols](#symbols-in-rows-that-change) and
  [full repaints](#full-repaints).
- **Few frames, many coalesced commands:** messages arrive faster than frames
  are drawn. This is fine for a burst, but can also mean
  [slow work](#slow-work-in-update-or-view).

The metrics do not contain any times. An app can look perfect here and still
be slow. For a sample, run `./scripts/run_logging_metrics_demo.sh` in the
TermFlow repository.

## Measure the time: JMH

The `termflow-bench` module has [JMH](https://github.com/openjdk/jmh)
benchmarks of the layout and the renderer. Run one by name:

```bash
sbt "bench/Jmh/run -f1 -wi 3 -w 1 -i 5 -r 1 -prof gc BuildFrameBench"
```

`-prof gc` adds `gc.alloc.rate.norm`, the bytes allocated per call. It hardly
changes between runs, even on a busy machine, so it is good for comparing two
versions. The example below shows a benchmark of a whole app.

## Common causes

### Drawing rows nobody sees

The grid grows until every node in `RootNode.children` fits, and is cut to the
terminal size only afterwards. So 10,000 `TextNode`s below each other make a
grid of 10,000 rows. One text of 100,000 characters makes every row 100,000
cells wide.

Create nodes only for what is on the screen. `ListView`, `Table` and `LogView`
do this for you. `Tree` does it only if you pass `height`. Without it, `Tree`
makes a node for every row that is not inside a collapsed parent.

### Slow work in `update` or `view`

Both run on the one thread that also draws. While they work, nothing else
happens.

A timer makes a slow `update` worse. The runtime handles waiting messages
for up to 100 ms before it draws again, so the screen keeps changing. A timer
skips a tick while its previous one is still waiting, so ticks do not pile up.
But each key press still waits for the running `update`, and for one tick of
each timer. Messages that your own threads publish have no such limit.

- Move slow work to a `Future` with `Cmd.FCmd` or `Cmd.asyncResult`. See
  [Async work](tut/03-async.md).
- Do not sort or filter a large collection in `view`. Do it in `update` when
  the data changes, and keep the result in the model.

### Timers that tick too often

Every tick of `Sub.Every` asks for a new frame, even if `update` returns the
same model. A tick faster than 16 ms cannot be seen: with a 1 ms timer, a test
app handled 1,000 ticks but drew 55 frames. Use the longest interval that looks
right, and [stop the timer](cookbook/timer-pause-resume.md) when nothing moves.

### Symbols in rows that change

Normally only the changed cells are written. But terminals do not agree on the
width of some characters. So a row with anything other than ASCII, box drawing
(`│ ─ ┌`) or block elements (`█ ░`) is written again as a whole when one of its
cells changes. That includes `✓`, `é`, `…`, emoji, the `Spinner.Braille`
frames and the `▸` that marks the selected row of a `ListView`.

| One cell changes in | Bytes, plain text | Bytes, with a symbol |
|---|---|---|
| one row of 80 columns | 15 | 261 |
| each of 24 such rows | 375 | 7,332 |

On a local terminal you will not notice this. Over a slow connection you may.
Then use `Spinner.Line`, or give the spinner a row of its own.

### Long logs

`LogView` reads only the lines it shows and those below them, so following the
end of a log is cheap at any length. `LogView.maxScroll` and
`LogView.displayLineCount` read every line. For 100,000 lines of 80 characters,
`maxScroll` allocated 6.4 MB per call, and drawing the end of the log 14 KB.
Do not call them in `view`, and limit the buffer, as in
[Stream output](cookbook/streaming-output.md).

### Full repaints

The screen is cleared and drawn again after a terminal resize, and when the
size of the frame changes. A full 80x24 screen of text is about 6,000 bytes;
one changed cell is 15. Give `RootNode` the size of the terminal, not the size
of the content, so the frame keeps its size.

## Example: a list of 10,000 jobs

This app shows a list and counts ticks. It stops by itself after 10 seconds.

```scala
package termflow.bench

import termflow.tui.*
import termflow.tui.Tui.*
import termflow.tui.TuiPrelude.*

object Jobs:
  final case class Model(jobs: Vector[String], ticks: Int)

  enum Msg:
    case Tick

  def rows(m: Model): List[VNode] =
    m.jobs.zipWithIndex.toList.map((job, i) => TextNode(1.x, (i + 2).y, List(job.text)))

  object App extends TuiApp[Model, Msg]:
    def init(ctx: RuntimeCtx[Msg]): Tui[Model, Msg] =
      Sub.Every(100, () => Msg.Tick, ctx)
      Model(Vector.tabulate(10000)(i => s"job $i waiting"), ticks = 0).tui

    def update(m: Model, msg: Msg, ctx: RuntimeCtx[Msg]): Tui[Model, Msg] =
      val next = m.copy(ticks = m.ticks + 1)
      if next.ticks == 100 then Tui(next, Cmd.Exit) else next.tui

    def view(m: Model): RootNode =
      val header = TextNode(1.x, 1.y, List(s"${m.jobs.size} jobs, tick ${m.ticks}".text))
      RootNode(80, 24, header :: rows(m), input = None)

    def toMsg(input: PromptLine): Result[Msg] = Left(TermFlowError.Validation("no prompt"))

  def main(args: Array[String]): Unit = TuiRuntime.run(App)
```

The screen looks right, but `rows` makes a node for all 10,000 jobs. The fix is
to let `ListView` draw the 23 that fit:

```scala
import termflow.tui.widgets.ListView

def rows(m: Model): List[VNode] =
  given Theme = Theme.dark
  val list = ListView.State.of(m.jobs, visibleRows = 23)
  List(ListView.view(list, at = Coord(1.x, 2.y), lineWidth = 80))
```

To measure it, put the app and this benchmark in
`modules/termflow-bench/src/main/scala/termflow/bench/`. `driver.frame` calls
`view` and builds the grid.

```scala
package termflow.bench

import org.openjdk.jmh.annotations.*
import termflow.testkit.TuiTestDriver
import termflow.tui.AnsiRenderer.RenderFrame

@State(Scope.Thread)
@BenchmarkMode(Array(Mode.AverageTime))
@OutputTimeUnit(java.util.concurrent.TimeUnit.MICROSECONDS)
class JobsBench:
  private val driver = TuiTestDriver(Jobs.App, width = 80, height = 24)
  driver.init()

  @Benchmark def frame: RenderFrame = driver.frame
```

```bash
sbt "bench/Jmh/run -f1 -wi 3 -w 1 -i 5 -r 1 -prof gc JobsBench"
```

| | Before | After |
|---|---|---|
| Rows in the grid | 10,001 | 24 |
| Allocated per frame (`gc.alloc.rate.norm`) | 19.4 MB | 0.18 MB |
| Time per frame | 41 ms (± 39) | 0.04 ms (± 0.03) |

Measured on an Apple M1 Max with JDK 21, while other programs kept the machine
very busy. The times are therefore rough, as the error ranges show. The
allocation is reliable: it varied by less than 0.01 %.

41 ms is more than twice the 16 ms a frame has. The metrics log does not show
this. Run the app with metrics on and `sbt "bench/runMain termflow.bench.Jobs"`:
it drew 98 frames in 10 seconds before the fix and 99 after. It even wrote more
bytes after it (4,192 instead of 2,977), because `ListView` fills its rows with
spaces up to `lineWidth`.

When you have finished, delete both files and run `sbt bench/clean`. Without
that, the next JMH run fails because it still looks for `JobsBench`.

## Benchmark baselines

JMH results for the layout and the renderer, from one run on one machine.

> **These numbers are not a pass/fail limit.** They depend on the hardware, the JVM and what else is running. Use them to spot large regressions, and record your own on your machine to compare. The bench module is not part of `ciCheck`; CI only checks that it runs (`bench.yml`).
>
> They are older than 0.5.0, which changed how `diff` writes a frame. Run `AnsiDiffBench` and `SineWaveFrameBench` again before you compare with them.

### Recording environment

| | |
|---|---|
| Date | 2026-06-15 |
| JDK | Amazon Corretto 21.0.7 (build 21.0.7+6-LTS) |
| CPU | Apple M4 Max (14 cores) |
| OS | macOS 26.5.1 (arm64) |
| JMH | 1.37 |

Command (full sweep, JSON export):

```bash
sbt "bench/Jmh/run -f1 -wi 3 -w 1 -i 5 -r 1 -rf json -rff jmh-result.json"
```

Modest iteration counts (1 fork, 3×1s warmup, 5×1s measurement) keep a full ~44-variant sweep to ~6 minutes; raise `-wi`/`-i`/`-f` for tighter error bars when investigating a specific regression.

### NoOpBench

Harness sanity check — sums ints into a Blackhole; not TermFlow work.

| Method | Mode | Score | Error | Units |
|---|---|---|---|---|
| `sumInts` | avgt | 261.091 | ± 9.779 | ns/op |

### LayoutMeasureBench

`Layout.measure` over the shared fixture trees.

| Method | shape | size | Mode | Score | Error | Units |
|---|---|---|---|---|---|---|
| `measure` | fillRow | large | avgt | 1533.921 | ± 128.975 | ns/op |
| `measure` | fillRow | medium | avgt | 354.332 | ± 9.008 | ns/op |
| `measure` | fillRow | small | avgt | 87.277 | ± 1.496 | ns/op |
| `measure` | flatRow | large | avgt | 1469.828 | ± 41.956 | ns/op |
| `measure` | flatRow | medium | avgt | 331.340 | ± 6.102 | ns/op |
| `measure` | flatRow | small | avgt | 78.525 | ± 2.776 | ns/op |
| `measure` | grid | large | avgt | 3213.448 | ± 46.789 | ns/op |
| `measure` | grid | medium | avgt | 767.555 | ± 7.275 | ns/op |
| `measure` | grid | small | avgt | 216.752 | ± 3.733 | ns/op |
| `measure` | nestedColumn | large | avgt | 1586.366 | ± 47.705 | ns/op |
| `measure` | nestedColumn | medium | avgt | 377.956 | ± 49.906 | ns/op |
| `measure` | nestedColumn | small | avgt | 91.075 | ± 1.641 | ns/op |

### LayoutResolveBench

`Layout.resolve` (natural) and `Layout.resolveTo` (budgeted) over the fixtures; `fillRow` is the shape that drives the Fill even-split path under a budget.

| Method | shape | size | Mode | Score | Error | Units |
|---|---|---|---|---|---|---|
| `resolveBudgeted` | fillRow | large | avgt | 5.076 | ± 0.3362 | us/op |
| `resolveBudgeted` | fillRow | medium | avgt | 0.8027 | ± 0.0466 | us/op |
| `resolveBudgeted` | fillRow | small | avgt | 0.2257 | ± 0.0264 | us/op |
| `resolveBudgeted` | flatRow | large | avgt | 3.883 | ± 0.0867 | us/op |
| `resolveBudgeted` | flatRow | medium | avgt | 0.4851 | ± 0.0107 | us/op |
| `resolveBudgeted` | flatRow | small | avgt | 0.1226 | ± 0.0061 | us/op |
| `resolveBudgeted` | grid | large | avgt | 4.994 | ± 0.2416 | us/op |
| `resolveBudgeted` | grid | medium | avgt | 1.460 | ± 0.0332 | us/op |
| `resolveBudgeted` | grid | small | avgt | 0.3384 | ± 0.0136 | us/op |
| `resolveBudgeted` | nestedColumn | large | avgt | 3.339 | ± 0.1884 | us/op |
| `resolveBudgeted` | nestedColumn | medium | avgt | 0.9636 | ± 0.0094 | us/op |
| `resolveBudgeted` | nestedColumn | small | avgt | 0.3368 | ± 0.0192 | us/op |
| `resolveNatural` | fillRow | large | avgt | 4.679 | ± 0.0894 | us/op |
| `resolveNatural` | fillRow | medium | avgt | 0.6532 | ± 0.0586 | us/op |
| `resolveNatural` | fillRow | small | avgt | 0.1659 | ± 0.0089 | us/op |
| `resolveNatural` | flatRow | large | avgt | 4.642 | ± 0.4090 | us/op |
| `resolveNatural` | flatRow | medium | avgt | 0.6632 | ± 0.0160 | us/op |
| `resolveNatural` | flatRow | small | avgt | 0.1600 | ± 0.0083 | us/op |
| `resolveNatural` | grid | large | avgt | 6.156 | ± 0.1595 | us/op |
| `resolveNatural` | grid | medium | avgt | 1.552 | ± 0.0472 | us/op |
| `resolveNatural` | grid | small | avgt | 0.4230 | ± 0.0791 | us/op |
| `resolveNatural` | nestedColumn | large | avgt | 4.648 | ± 0.1263 | us/op |
| `resolveNatural` | nestedColumn | medium | avgt | 1.272 | ± 0.0347 | us/op |
| `resolveNatural` | nestedColumn | small | avgt | 0.3976 | ± 0.0453 | us/op |

### BuildFrameBench

`AnsiRenderer.buildFrame` on a representative `RootNode`.

| Method | Mode | Score | Error | Units |
|---|---|---|---|---|
| `buildFrame` | avgt | 39.012 | ± 1.269 | us/op |

### AnsiDiffBench

`AnsiRenderer.diff(Some(prev), cur)` across controlled before/after frame pairs.

| Method | scenario | Mode | Score | Error | Units |
|---|---|---|---|---|---|
| `diff` | fullScreen | avgt | 88.689 | ± 1.388 | us/op |
| `diff` | identical | avgt | 25.977 | ± 0.6807 | us/op |
| `diff` | singleCell | avgt | 29.550 | ± 1.001 | us/op |
| `diff` | singleRow | avgt | 28.862 | ± 8.039 | us/op |

### SineWaveFrameBench

End-to-end per animation tick: advance phase → `view` → `buildFrame` → `diff`, via `TuiTestDriver`.

| Method | size | Mode | Score | Error | Units |
|---|---|---|---|---|---|
| `frame` | 200x50 | avgt | 200.413 | ± 5.011 | us/op |
| `frame` | 80x24 | avgt | 38.426 | ± 0.4645 | us/op |

