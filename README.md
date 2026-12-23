# hive-repl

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
| `code repl close`, `stop` | Close your session, or stop a JVM. |

An unknown session name is an error. No other session is used in its place.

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
host's event backbone and, with their duration, to its metrics. Other addons
subscribe through the hooks `:repl/subscribe!`, `:repl/snapshot` and
`:repl/doc`. Evaluated code is left out unless `:repl/feed-code?` is true.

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
