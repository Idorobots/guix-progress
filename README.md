# guix-progress

A Guix extension for tracking derivation build progress.

```sh
guix progress -- build hello       # Run a normal Guix command and record its work.
guix progress                      # Watch progress in a separate terminal.
```

![tui](./images/tui.png)

## Install as a channel

Add this entry to your channels, alongside the Guix channel:

```scheme
(cons (channel
       (name 'guix-progress)
       (url "https://github.com/Idorobots/guix-progress")
       (branch "main"))
      %default-channels)
```

Run `guix pull` after the implementation has been committed and published. The
channel builder compiles the `modules/` tree selected by `.guix-channel` and
bundles **GNU Guile-Ncurses**, including its compiled modules and native library
dependencies. Guix downloads or builds those dependencies automatically and
exposes them through the channel's module search paths. After pulling, run:

```sh
guix progress
```

Ncurses is loaded when opening the interactive viewer. Recording commands and
plain-text `--once` snapshots do not load it; no daemon modification is needed.

## Commands

Use `--` to separate progress options from the underlying Guix command:

```sh
guix progress -- build PACKAGE
guix progress -- package -m manifest.scm
guix progress -- system image --system=armhf-linux configuration.scm
guix progress --record-only -- build PACKAGE
```

The wrapper preserves the command's stdout, diagnostics, arguments and exit
status. Session announcements go to stderr; `--record-only` suppresses those
announcements. The wrapper records activity while keeping the original command's
terminal available; the no-argument invocation owns the full-screen display.
Closing the viewer does not cancel the build. Interrupting the wrapped command
retains its interruption status.

### Time-machine

Prefer running progress inside the selected Guix:

```sh
guix time-machine -C channels.scm -- progress -- build hello
```

The reverse nesting is also supported:

```sh
guix progress -- time-machine -C channels.scm -- build hello
```

In that form progress inserts a recording invocation after time-machine's `--`
and resumes the same session through its process replacement. The extension
must be discoverable in the selected Guix environment too.

### Viewer options

```sh
guix progress --once                 # Plain-text snapshot; also the non-TTY default.
guix progress --list-sessions        # Date, status, session ID and command.
guix progress --session              # Browse all recorded sessions.
guix progress --session=12345        # Open a session directly (ID prefix accepted).
guix progress --refresh=1            # Refresh once per second.
guix progress --state-directory=DIR  # Alternate storage, for either mode.
```

| Key | Action |
|---|---|
| `q`, `F10`, `Ctrl-C` | Close the viewer |
| `Ctrl-Z` | Suspend with the terminal restored; resume with the shell's `fg` |
| `Tab` | Next active session |
| `S` | Open the session browser |
| `j` / `k`, up / down | Select a derivation |
| Escape | Clear the selection and follow the command's output |
| Page up / down | Move by a screen |
| Left / right | Collapse / expand the selected tree node |
| `/`, then text | Filter names, hashes or states; Enter/Escape finishes editing |
| `T` | Toggle dependency tree / flat list |
| `s` | Sort by state; press again to restore the default order |
| `b` | Sort by build system; press again to restore the default order |
| `t` | Sort by elapsed time; press again to restore the default order |
| `p` | Sort by phase; press again to restore the default order |
| `d` | Sort by derivation name; press again to restore the default order |
| `a` | Show / hide recorded cached roots |
| Enter | Show / hide selected derivation details |

In the session browser, `j`/`k`, arrows, Page Up/Down, and Enter select a
session. `q` closes the browser; when it was opened with `S`, closing it
returns to the dashboard.

Only one sort criterion is active at a time. Pressing a different sort key
switches criteria, while pressing the active key turns sorting off and returns
to the default ordering. The active criterion is underlined in the column
heading. In the flat list the default order is the current build first, then
pending work in the order the daemon will build it, then completed work in
build order.

At startup the viewer opens the newest running session. Sessions spawned while
the viewer is open are added automatically without changing the current
selection. A session remains viewer-active after it completes, so several
sessions can be started and compared with `Tab` until the viewer is closed.
`Tab` never cycles through archived sessions.

When no session is running at startup, the viewer opens the session browser
instead. Selecting a past session makes it active for that viewer. An
automatically opened browser switches to the first new active session as soon
as one appears; `--session` keeps the browser open until a selection is made.

The viewer leaves terminal mouse reporting disabled, so normal terminal text
selection works while the dashboard updates.

The viewer uses ncurses for terminfo-based keyboard and mouse decoding, buffered
screen updates, colors, Unicode cell widths and terminal resizing. Monochrome
terminals use reverse video for selection. `ESCDELAY` can override the default
25 ms Escape-key disambiguation delay.

### Dashboard layout

The first header line identifies the active session as
`GUIX PROGRESS - 1/3 - session_id - 0:20`, with the current position out of all
viewer-active sessions and the elapsed duration after the session ID. The current
clock is right-aligned on that line. The command being recorded follows on the
second line and wraps to the terminal width. Below the blank separator are CPU,
MEM, DISK, and LOAD bars. DISK measures used space divided by the total size of
the filesystem containing `/gnu/store`, including when the store is on a separate
mount. LOAD uses the 15-minute average normalised by CPU count, like Glances.

Host system details and IP appear beside CPU. MEM and DISK show total, used, and
free capacity in binary units; memory's free value is available memory, including
reclaimable caches. LOAD shows the 1-, 5-, and 15-minute averages. Numeric values
are aligned vertically, with separate unit columns. Unavailable metrics show
`n/a`, and narrow terminals clip the extra statistics to fit. The result is shown
under the stage in the statistics column.

Build and substitution totals occupy a dedicated left column beside the
derivation table. The table takes the remaining width; on terminals narrower
than 90 columns the statistics column is hidden so the table stays usable. The
derivation list is clipped to the available rows and scrolls normally. Folded
tree nodes are marked with `[+]`.

### Live log pane

The TUI starts with no derivation selected and follows the command log. Selecting
a derivation switches the bottom pane to its build log, refreshed as new output
arrives. The selection follows the derivation identity when sorting or live state
changes the row order, including the specific occurrence of a shared dependency
in the tree.

With no derivation selected, the pane shows the **last ten lines of the wrapped
command's combined stdout/stderr**, including output from child processes.
Press Escape to switch to that view; selecting a row switches back to its build
log. Commands with no derivations show command output automatically.

When a derivation is selected, a footer at the bottom shows its full path,
state, and outputs (or error), followed by its build log. The build-log heading
names the full log file when known. Press Enter to hide or show the additional
details.

## What the numbers mean

- **Known builds** are unique derivation identities in plans reported by this
  client, including sources, profile hooks and grafts when they require builds.
- **Running**, **succeeded** and **failed** follow daemon lifecycle events.
  Failed events are explicitly distinguished from Guix's combined completed list.
- **Reused** means previously pending outputs became valid without a build event
  for this client, for example because another client realized them.
- **Stopped** combines blocked dependents and cancelled work after a failed or
  interrupted command.
- **Substitutes** are store items, including cached source archives. They are
  counted separately from derivation builds.
- **Cached** roots are retained when the request exposes them. Guix may filter
  already-valid requests before notification; this is not an inventory of every
  cached package or its historical build dependencies.
- Dependencies are a DAG. Repeated tree edges are marked **[shared]** and folded
  subtrees are marked **[+]**; counts and the flat list still include each work
  identity only once.
- The build system column is the **build machine** from the
  derivation/event. An x86_64 build may be cross-compiling ARM output.
- The target system column is the **output platform** for cross builds. It
  shows `-` when a recording has no target, including native builds and older
  sessions.
- Compile percentages, when available, describe the current build phase.

Plans can grow: configuration evaluation and grafting can submit new batches.
There is deliberately no promise that an initial total describes all future
work, or that package counts estimate remaining wall-clock time.

When a command replaces the main Guix process with an arbitrary program, the
recording marks the build session **handed-off**. When Guix instead forks and
waits for the program (as `guix shell` does here), the final command exit status
is retained. A vanished recording process is shown as **lost** rather than
being reported as a successful build.

## Storage and implementation

Sessions live in `$XDG_STATE_HOME/guix-progress`, defaulting to
`~/.local/state/guix-progress`. Override this with
`GUIX_PROGRESS_STATE_DIRECTORY` or `--state-directory=DIR`.

Each session has a private directory containing:

- `snapshot.scm`: a versioned data-only S-expression, replaced atomically;
- `events.scm`: an append-only, flushed lifecycle/plan journal.
- `logs/*.scm`: bounded per-derivation log tails, attributed by builder PID;
- `command-log.scm`: the bounded combined command-output tail.

Log previews retain at most ten recent lines plus an incomplete fragment; very
long preview lines are bounded to 2,048 characters. They are separate from the
snapshot, so compiler output does not cause repeated rewrites of the complete
dependency graph. A periodic writer publishes the last burst even if the build
then goes quiet. Full derivation logs remain in Guix's normal log directory.

A small Guile helper tees the command's stdout/stderr descriptors through private
FIFOs, forwarding original bytes to their original destinations and updating the
preview. This also captures external child output, preserves binary stdout, and
continues across time-machine's exec handoff. Its temporary FIFOs are removed
when their writers close.

Snapshots are throttled during activity and flushed at plan and completion
boundaries. Viewers can reconnect without replaying logs; completed sessions
remain available until you remove their directories. The viewer reads these
files and does not initiate builds or substitute queries.

The process-local adapter instruments Guix's existing `build-notifier`,
`derivation-build-plan` and status-reporting helpers. It observes the plan the
command already computes, so normal commands do not make a second substitute
query. API-boundary build handlers and a fallback status reporter cover direct
store use without a command notifier, including calls inside a script loader.
Original bindings are restored when the command unwinds. Exec adapters
preserve session handoffs and do not mistake forked helpers for the main client.

`build-aux/build-self.scm` is the channel self-build entry point. It uses Guix's
channel compiler, then creates a union of the extension and Guile-Ncurses outputs.
The resulting channel supplies both Scheme and compiled module trees, and store
references retain the native dependency closure.

This is client-side instrumentation, not a global daemon dashboard: commands
started without progress are not listed. Standard build/package/system helpers
are covered; a custom extension that replaces both notification and status
machinery needs an adapter. Nested independent Guix processes are not
automatically instrumented. The adapter uses some private Guix helpers and has
been tested against **Guix 1.5.0, revision
`2bc642182e5e7914c1ea4deb696b8e3566b12b3f`**, with Guile 3.0 on Linux.

## Local development and tests

The development manifest supplies Guile-Ncurses and the Python `pyte` terminal
emulator used by the PTY tests:

```sh
guix shell -m manifest.scm
```

Inside that environment:

```sh
# Run guix progress from this checkout, even if a channel version is installed.
./pre-inst-env guix progress
./pre-inst-env guix progress --once
./pre-inst-env guix progress -- build hello
```

`pre-inst-env` loads the checkout's sources after Guix initializes its channel
paths, overriding installed and cached versions of the extension. Setting only
`GUILE_LOAD_PATH` or `GUILE_LOAD_COMPILED_PATH` is insufficient because Guix
prepends installed channel paths at startup. Run the launcher again after source
edits; no compilation step or `guix pull` is required.

```sh
make check        # Compile channel modules, checking unbound-variable warnings.
make unit         # Session, event, tree, rendering and handoff tests.
make integration  # Actual daemon builds and pseudo-terminal interaction.
make test         # Unit + integration.
guix repl tests/channel.scm  # Build the channel and a temporary pull-style profile.
```

Integration tests require Python 3, `pyte`, Guile-Ncurses and a reachable Guix
daemon. They compile and run the channel modules, build tiny packages with a
shared dependency, attach a real pseudo-terminal viewer, exercise
navigation/filtering/resizing, and verify
terminal restoration, dry runs, failures, stdout, interruption and exec/resume.
Assertions inspect the emulated terminal screen rather than depending on a
particular sequence of redraw escape codes. CLI tests force the checkout's
modules even when another version of the channel is installed.
Log tests cover live updates, quiet builds, parallel job attribution, bounded
tails, cleared selections, child output, split UTF-8, binary forwarding, and
historical compressed logs.
The channel installation test uses Guix's channel self-build dispatch, verifies
the Guile-Ncurses store references, and starts the viewer in a temporary profile
with an empty home and no ambient Guile module or extension paths.
Fresh test-only package versions make cache hits independent of prior runs.

## License

The original guix-progress code is licensed under the [MIT License](LICENSE).
Guix and the GNU Hello/Which demo packages retain their upstream licenses.
The MIT license does not replace those licenses; distributing a combined work
with Guix must also comply with Guix's GPL requirements.
