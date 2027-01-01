# hive-repl

<!-- hive-badges -->

[![Clojars Project](https://img.shields.io/clojars/v/io.github.hive-agi/hive-repl.svg)](https://clojars.org/io.github.hive-agi/hive-repl)
[![cljdoc](https://cljdoc.org/badge/io.github.hive-agi/hive-repl)](https://cljdoc.org/d/io.github.hive-agi/hive-repl/CURRENT)
[![release](https://github.com/hive-agi/hive-repl/actions/workflows/release.yml/badge.svg)](https://github.com/hive-agi/hive-repl/actions/workflows/release.yml)
[![License: MIT](https://img.shields.io/badge/License-MIT-blue.svg)](https://opensource.org/licenses/MIT)

<!-- /hive-badges -->

![hive-repl: a honeycomb ribbon folded into an infinity sign, with ( ) in the left loop and user=> in the right one](art/splash-lattice.png)

Warm Clojure REPLs for agents, with no editor. One JVM per worktree is kept
warm and shared; every agent gets its own nREPL session on it. A hive IAddon.

```
repl: 1 JVM(s), 2 session(s)

proj-ac86a89b (ready)

dir     : /work/proj
process : port 37683, pid 1481193, heap cap 2g
load    : free, last used 5s ago
aliases : test
vitals  : heap 49/2048 MB (2%), rss 243 MB, cpu 12%, 14 threads, gc 13x 159 ms
evals   : 3, 0 failed, p50 57 ms, max 331 ms

session     │ agent  │ evals
ling-1@proj │ ling-1 │ 1
ling-2@proj │ ling-2 │ 1
```

The same view in a live session, called from Claude Code, with names and paths
replaced. The first JVM was
started by the pool. The second already ran and was attached by port, so the
pool never stops it. The bars are heap use over time.

![Output of `code repl status` in Claude Code: two ready JVMs, each with its directory, port, pid, load, vitals, eval counts, a small bar chart and a table of sessions and agents](art/repl-status.png)

## What is shared and what is not

- **A JVM belongs to a key:** worktree, aliases, the content of the deps files
  and extra JVM options. Two worktrees never share one. When the deps files
  change, the next spawn starts a fresh JVM.
- **A session belongs to an agent.** `*ns*`, `*1`, bindings and interrupts are
  its own. Vars are shared by everyone in the JVM.
- **`exclusive=true` runs alone.** It waits for the evals of other agents and
  keeps new ones out. Use it for reloads and test runs. `load-file` always does.
  `repl lease` holds the JVM across several calls.

## Commands

The addon contributes the `repl` subdomain to the host's `code` tool.

| Command | What it does |
|---|---|
| `code repl spawn directory=<dir>` | Your session on the warm JVM of `dir`. Starts the JVM when none fits. |
| `code repl eval session=<name> code=<code>` | Evaluate. With `directory` in place of `session`, your session there is found or opened. |
| `code repl attach port=<port>` | Your session on an nREPL that already runs. |
| `code repl doc`, `info`, `complete`, `apropos`, `load-file` | The usual REPL questions. |
| `code repl interrupt`, `lease`, `release` | Take turns. |
| `code repl status`, `sessions`, `vitals`, `feed` | See the pool. |
| `code repl feed open`, `feed close` | A live `repl` panel in whichever vessel runs. |
| `code repl log` | What was evaluated and what came back. |
| `code repl log open`, `log close` | The same, live, in whichever vessel runs. |
| `code repl close`, `stop` | Close your session, or stop a JVM. |

An unknown session name is an error. No other session is used in its place.

## See what was evaluated

Every eval that goes through the pool is traced: who ran it, in which session
and namespace, the code, the output, the values, how long it took and how it
ended. Output is there as it arrives, before the eval ends.

```
;; 14:02:11  ling-1@proj  on proj-ac86a89b
user=> (do (println "warming") (reduce + (range 10)))
warming
=> 45
;; ok, 12 ms
```

The trace is plain data and every view of it is a projection:

- **In a terminal.** `repl spawn` answers a `tail -F` command. Each session has
  a transcript file that grows while its evals run.
- **For an agent.** `code repl log` answers the newest evals of everyone. Narrow
  it with `session`, `agent`, `jvm`, `directory`, `query` (text in the code or
  the output) or `failed=true`. `format=json` answers data. Each answer names a
  cursor; `since=<cursor>` answers only what changed after it, so an agent can
  follow another one. Long text is cut; `id=<eval>` or `full=true` is not.
- **In an editor.** `code repl log open` keeps a panel up to date in every
  vessel that registered a `hive-vessel` renderer, such as Emacs or Vim. It takes
  the same filters, one panel each. In Emacs the buffer is `*hive:repl-log*`. An
  editor started later shows the panel at the next eval.
- **For an addon.** The hooks `:repl/trace` (a query to entries),
  `:repl/trace-doc` (a query to a `hive-vessel` document) and
  `:repl/trace-subscribe!` (each event as it happens). A new kind of view, for
  example a browser page, needs only one of these. `hive-repl.trace` has the
  schemas.

Know its limits:

- Every agent on this host can read every trace.
- Strings that look like tokens, private keys or named secrets are replaced by
  `<redacted>`. That is a help, not a guarantee: `println` of a map prints its
  strings without quotes, and those are not recognized.
- The trace is kept in memory and forgets the oldest evals first. A transcript
  can be read by its owner only and is deleted with its session.
- An editor connected straight to the JVM's port does not go through the pool,
  so what is evaluated there is not traced.

### Evals as spans

`:repl/export` sends every ended eval to a telemetry backend as an
OpenTelemetry span, through
[hive-ttracking-trace](https://github.com/hive-agi/hive-ttracking). It is off by
default.

```clojure
{:repl/export {:exporter/kind :otlp-http
               :otlp/endpoint "http://localhost:4318/v1/traces"}}   ; Tempo, Jaeger, a collector
```

- A span says who ran the eval, in which session, JVM, directory and namespace,
  how long it took and how it ended. A failed eval names the class of its
  exception. Code and output are sent only with `:repl/export-code? true`,
  masked like the trace and cut to 2000 characters each.
- The trace id is the eval's id without its dashes, so a trace in Tempo leads to
  `repl log id=` and back.
- `repl eval traceparent=<W3C header>` makes the eval a child of the caller's
  span instead. A caller that does not sample its trace gets no span.
- Spans wait in a bounded queue. A slow or dead backend drops spans and never
  holds an eval. The addon's health counts what was sent, dropped and refused.
- `:file` and `:memory` exporters exist too.

## CIDER

The pool also implements `hive-spi.cider.ports/ICiderPort`, so code written
against that port works unchanged. `:repl/cider` decides who serves `code cider`
and the default port:

- `:fallback` (default): an editor addon that answers keeps both. The pool
  answers for its own sessions, and for everything while no editor answers.
- `:always`: the pool serves both.
- `:never`: neither is touched.

To use Emacs on a pooled JVM, run `M-x cider-connect-clj` with host `127.0.0.1`
and the port from `code repl sessions`. The port is also in the project's
`.nrepl-port`, unless that file already names a live server.

## Safety

- Port 7910 is refused before any connection, and no config allows it.
- A process is signalled only when its pid, its start time and the marker on
  its command line all match a JVM this addon started.
- An attached JVM is never stopped. Attaching with a `directory` fails when the
  server runs in another project.
- Pooled JVMs listen on `127.0.0.1` only.
- `stop` is refused while other agents use the JVM, unless `force=true`.
- After a crash of the host, the next start adopts the JVMs left behind. A
  normal shutdown stops them. When no host returns, an orphaned JVM ends itself
  after `:repl/idle-ms`.

## Telemetry

Starts, stops, sessions, leases and evals are events. They go to the
host's event backbone and, with their duration, to its metrics (area `repl`:
`project metrics hotspots area=repl`). Other addons
subscribe through the hooks `:repl/subscribe!`, `:repl/snapshot` and
`:repl/doc`. Evaluated code is left out unless `:repl/feed-code?` is true; an
eval event names its entry in the trace instead.

[hive-repl-olympus](https://github.com/hive-agi/hive-repl-olympus) shows the
focused agent's sessions and evals in Olympus.

## Configuration

Set under `:addon/config`.

| Key | Default | Meaning |
|---|---|---|
| `:repl/max-jvms` | `4` | Pooled JVMs at most. An unused one makes room for a new one. |
| `:repl/heap` | `"2g"` | Heap cap of each JVM. Wins over the project's aliases. |
| `:repl/min-free-mb` | `1024` | No JVM starts with less memory available. |
| `:repl/idle-ms` | 45 min | An unused JVM is stopped after this. |
| `:repl/evict-grace-ms` | 5 min | A JVM with open sessions makes room only after this long unused. |
| `:repl/eval-timeout-ms` | 10 min | An eval is interrupted after this. |
| `:repl/lease-ms` | 5 min | How long a lease holds. |
| `:repl/tick-ms` | 15 s | Interval of vitals and clean-up. `0` turns both off. |
| `:repl/on-shutdown` | `:stop` | `:keep` leaves the JVMs for the next host. |
| `:repl/cider` | `:fallback` | See above. |
| `:repl/panel?` | `false` | Open the live panel at start. |
| `:repl/feed-code?` | `false` | Put evaluated code in events. |
| `:repl/trace?` | `true` | Trace evals. |
| `:repl/trace-max` | `500` | Evals kept. |
| `:repl/trace-chars` | `4000000` | Characters kept over all evals. |
| `:repl/trace-files?` | `true` | Write a transcript per session. |
| `:repl/trace-file-max` | `2000000` | Bytes after which a transcript starts anew. |
| `:repl/export` | `nil` | Where evals go as spans, see above. Needs `:repl/trace?`. |
| `:repl/export-code?` | `false` | Put code and output in those spans. |
| `:repl/output-max` | `60000` | Characters of output kept per eval, in the answer and in the trace. |
| `:repl/middleware` | `[]` | nREPL middleware, e.g. `["cider.nrepl/cider-middleware"]`. |
| `:repl/extra-deps` | `{}` | Dependencies added to every pooled JVM. |

The pool starts JVMs through the `clojure` command. Babashka, shadow-cljs and
remote REPLs can be attached by port but not started.

## Development

```bash
clojure -M:nrepl         # REPL with the tests on its path
clojure -M:test          # unit tests, no JVM started
clojure -M:integration   # starts real JVMs, 256 MB each
```

MIT license.

<!-- addon-links:start -->
## Connected addons

These addons build on it:

- [hive-repl-olympus](https://github.com/hive-agi/hive-repl-olympus): hive-repl lens for Olympus: an agent's REPL sessions, JVMs and recent evals when it is focused

The [whole graph](https://github.com/hive-agi/.github/blob/main/skills/hive-addons/references/graph.md) shows how all hive addons connect.
<!-- addon-links:end -->
