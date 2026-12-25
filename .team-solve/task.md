---
system: optimize-backend-simplex
test-system: optimize-backend-simplex/tests
brief: ../lane-cl-stack-optimize-op7-9a1f/docs/capabilities/optimize.md
---

# optimize-backend-simplex 0.3.0: its own bounds and entailment on the region

Queue item: https://github.com/egao1980/cl-stack/issues/1143 (slice OP7, the backend half).

Build what the brief's section `## OP7 contract: optimize-protocol 0.6.0, optimize-backend-simplex 0.3.0`
says under `### optimize-backend-simplex 0.3.0`, with **The backend side**, **Evidence** and **Budget** of
its `### Rules`. The OP0 and OP3 sections (`### optimize-backend-simplex 0.1.0`, `### The backend:
optimize-backend-simplex 0.2.0`, both with their "As built") still hold for everything they say. Locked
decisions in the brief stay locked. `tests/` is the specification where the brief is silent.

optimize-protocol 0.6.0 is published. It answers `implied-bounds`, `entails-p` and `project` for this
backend today, through its default methods: two cold solves for bounds, one or two for an entailment. So
at the contract commit the answers are already right, and the tests of the answers pass. What fails is
what this slice builds.

## What to build

In `src/`, on `simplex-backend`:

- **`backend-capabilities`** becomes `(:linear :integer :exact :duals :certificate :bounds)`. No
  `:project`.
- **`backend-implied-bounds`** `(backend region expression &key budget)` → `lower, upper, status`: its own
  method. Feasibility is reached once; the minimum and the maximum are found from that one feasible
  dictionary.
- **`backend-entails-p`** `(backend region relation &key budget)` → `entailed-p, evidence, decided-p`: its
  own method. One optimisation for `<=` or `>=`, two for `=`, from one feasible dictionary. Evidence
  always (this backend has duals and certificates), of the shapes of the brief's **Evidence** table:
  multipliers from the duals of the optimisation, the Farkas multipliers of an empty region as
  `(:infeasible :multipliers M)`, a point of the region for `(:not-entailed :values …)`; when the
  optimisation is unbounded the point is moved along the ray until the constraint fails. Any evidence
  `check-entailment` accepts will do: the tests never compare evidence with `equal`, except to say that a
  run resumed under a budget returns what the run without a budget returned.
- **No `backend-project`.** Projection stays the protocol's elimination, which asks this backend through
  `backend-implied-bounds`. No elimination of any kind in this repository (cl-stack#1127).

Both methods are given the **region** (`problem-region`: real variables, no objective, no soft rows). The
kinds of the caller's problem never reach the backend, and `:integer` plays no part. `backend-solve` and
everything 0.2.0 does are unchanged: every 0.2.0 test passes as it is, except `capabilities` in
`tests/simplex.lisp`, whose list the contract changed in a commit of its own.

The protocol's default methods (`src/region.lisp` in optimize-protocol 0.6.0) are what the two methods
must agree with, answer for answer.

## The laws the tests pin (the contract author's reading, for the owner's review)

The brief says three things about cost: feasibility is reached once; the minimum and the maximum are
found from the same dictionary; the statistics cover an operation as they cover a solve. It gives no
numbers. The tests need numbers, so the contract author read the sentences as follows. **None of this is
the owner's wording.** `tests/region-cost.lisp` states the laws in its header and computes every expected
count from ordinary solves on the same backend.

Let `F` be the iterations of `solve` on the region with no objective (the pivots that reach a feasible
dictionary, plus the pass that then finds nothing to do), and `Cmin`, `Cmax` the iterations of the cold
solves that minimise and maximise the expression over the region. The feasibility pivots of a solve do
not depend on its objective, so both cold solves begin with the same `F - 1` pivots and go on from the
same feasible dictionary.

1. **Statistics of an operation.** `:iterations` counts passes over a dictionary and `:pivots` counts
   pivots, as in a solve, over the whole operation. The feasibility pivots are counted once, each
   optimisation starts from the feasible dictionary they reach, and each optimisation ends with the one
   pass that answers it:

   | Operation | `:iterations` | `:pivots` |
   |---|---|---|
   | `implied-bounds`, the region has a point | `Cmin + Cmax - F + 1` | 2 less |
   | `entails-p` of `<=` or `>=` | those of its one solve (`Cmax` of left minus right for `<=`, `Cmin` for `>=`) | 1 less |
   | `entails-p` of `=`, entailed | as `implied-bounds` of left minus right | 2 less |
   | `entails-p` of `=`, not entailed | one of the three rows above: which side is tried first is yours | |
   | either, on an empty region | `F` | `F - 1` |

   So the second optimisation starts from the dictionary where the first became feasible, not from where
   the first ended. Going on from the vertex of the minimum to the maximum gives other counts and fails
   the tests. A separate pass that only establishes feasibility, counted as an iteration, fails them too
   (one iteration too many).
2. **`simplex-backend-nodes`** is 1 after an operation that answered (a region is one relaxation) and 0
   after one that was cut short by the budget or a limit. `simplex-backend-statistics` keeps its shape,
   exactly `(:iterations n :pivots n)`.
3. **The statistics are of the last call** on the backend: a solve or an operation. After `project` they
   are those of the last question the elimination asked. They are set also when a handler leaves the
   operation, as for a solve.
4. **Superseded in 0.4.0** by the owner's decision of 2026-12-25 (#10): the budget is given to each
   optimisation anew, charged with the feasibility pivots it shares, so an operation needs
   `max(Cmin, Cmax)`. As sealed for 0.3.0: **Budget: one count over the operation.** `budget` is the number of iterations the whole operation may
   take, not an allowance given to each optimisation anew. Before the iteration that would pass it,
   `signal-budget-exceeded` with the caller's budget; `(store-value n)` allows `n` more and the operation
   goes on **in place**: same answer, same evidence, same totals as without a budget. Unhandled: `nil,
   nil, :budget` for bounds, `nil, nil, nil` for an entailment. A budget of exactly the iterations of the
   operation is enough; one less runs out once; `:budget 0` always runs out, with no iteration taken.
   (The brief's "each solve the operation runs is given `budget` as it is" describes the default methods,
   which cannot share an allowance. This method is one piece of work and has one count.)
5. **`project` gives its budget to each question.** That is the protocol's doing: it passes `:budget` to
   every `backend-implied-bounds` call. Each question is one operation with one count.
6. **The limits of 0.2.0.** `:node-limit` and `:time-limit` are checked once, before the operation takes
   a step, as before the root of a solve. `:node-limit 0` and `:time-limit 0` give the `:budget` answer
   with no iteration and no condition. Any other value does not stop an operation: an operation searches
   no tree.
7. **The capability list** is the 0.2.0 list with `:bounds` at its end, compared with `equal`.

## Tests at the contract commit

855 tests in `optimize-backend-simplex/tests`: the 488 of 0.2.0, 238 in `tests/region.lisp` (answers) and
129 in `tests/region-cost.lisp` (statistics, budget, limits, the cost of a projection).

**60 fail** on the unimplemented repository, all in `tests/region-cost.lisp` but one: `capabilities`
(1), `bounds-of-its-own-and-no-projection` (1), `bounds-cost-one-feasibility-phase-and-two-optimisations`
(18), `bounds-are-cheaper-than-two-cold-solves` (5), `an-entailed-equality-costs-what-bounds-cost` (7),
`statistics-are-of-the-last-call` (1), `statistics-when-a-handler-leaves-the-operation` (1),
`an-operation-has-one-budget-of-iterations` (11), `the-budget-is-not-given-to-each-optimisation-anew`
(4), `limits-that-leave-room-change-nothing` (1),
`every-question-of-a-projection-costs-what-bounds-cost` (9),
`a-projection-gives-each-question-the-budget` (1).

The other 795 pass, the 238 tests of the answers among them: they hold your two methods to what the
default methods answer today. The protocol's conformance suite, 666 exact and 237 accepted tests, passes
before and must pass after. Done is: all 855, and the conformance suite, in one `test-op`.

All 367 new tests passed on a throwaway prototype of the two methods, and each of fifteen deliberately
wrong prototypes failed some of them (two cold solves; going on from the minimum's vertex; a counted
feasibility pass; swapped bounds; rounded bounds; a dropped constant; a wrong dual sign; no move along
the ray; no evidence; always "not entailed"; a budget off by one; a budget per optimisation; no
statistics; limits ignored; nodes counted per optimisation). The prototype is not in the repository.

The whole test-op takes about 110 s on SBCL 2.6.11, Windows x86-64 (59 s at 0.2.0). Most of what was
added is the reference backend answering generated problems. A run of many minutes means something is
wrong with the methods, not with the tests.

## Rules

- **Exact rationals throughout.** No floats, no tolerance.
- **Public interface of optimize-protocol only**: what its package exports. Never
  `optimize-protocol::name`, `find-symbol` or its slots, tests included. `linear-form` reads an expression
  into terms and a constant (left minus right of a relation too); `problem-rows`,
  `signal-budget-exceeded` and the generic functions are exported. If something you need is not
  exported, stop and say so in `notes.md`: do not work around it and do not copy protocol code.
- **No elimination in the backend**, and no `backend-project` method.
- **Nothing exported is renamed or removed.** No new export is needed.
- **Conditions and restarts** (skill `cl-stack-conditions`): `check-type` and `type-error` for
  arguments, the protocol's `signal-budget-exceeded` / `store-value` for the budget, statuses as values.
  No private error dialect.
- Depends on `optimize-protocol` 0.6.0 or later and nothing else. No new dependencies. The test system
  also uses `optimize-protocol/conformance`, `optimize-protocol/acceptance`, `rove` and `rove-fixtures`.
- **README and version.** The `.asd` is at 0.3.0 already, with the floor on optimize-protocol at 0.6.0.
  Update `README.md`: a section on the region operations (the new capability, what the two methods do
  and share, the statistics and budget of an operation, the limits, that projection is the protocol's)
  and the 0.3.0 entry of its changelog (add the changelog section if the README has none).
- Do not edit `tests/`, this file or the brief. Do not delete or skip assertions. If a test looks
  impossible to pass, stop and say which and why in `notes.md`.

## Machine and tools (Windows)

- Windows 11, SBCL 2.6.11 only. The workspace root is `D:\work\cl-workspace`; this checkout is
  `lane-optimize-backend-simplex-optimize-op7-9a1f` in it.
- **Shell only through the workspace wrapper**, from the workspace root, PowerShell:
  `pwsh scripts/run_cmd.ps1 -- …`, Git as `pwsh scripts/run_cmd.ps1 -C <repo> -- git …`. Nothing bare. It
  prints a ten-line tail; read the log it names for more. No wait loops.
- **Lisp files only through the `lisp-code` MCP server** (`source-outline`, `source-read`,
  `source-find-*`, `edit`), paths relative to `D:/work/cl-workspace/`. No generic read, search or edit
  tool on `.lisp` / `.asd`, and no `git diff` of their content.
- **One named `lisp-image` connection** for the whole step: `repl-spawn` with `command: "ros +Q run --"`
  and `directory` this checkout (a plain spawn fails in a cl-repo project). `repl-eval` for experiments,
  `repl-compile` for changed forms, rerun the one test; no driver scripts and no new process per change.
  A call that runs past about 50 s is a job: `job-wait` for it, never start it again. One heavy job at a
  time. Disconnect with kill and make sure the process is gone before returning.
- **ASDF source registry of the image** (forward slashes; not the store's optimize-backend-simplex): this
  checkout; optimize-protocol 0.6.0 from
  `C:/Users/egao1/.local/share/cl-repository/systems/optimize-protocol/0.6.0/`, or, when that directory is
  not there yet, the worktree `D:/work/cl-workspace/lane-optimize-protocol-optimize-op7-9a1f/`; and under
  `C:/Users/egao1/.local/share/cl-repository/systems/`: `rove/0.15.1`, `rove-fixtures/0.1.2`,
  `logic-protocol/0.9.0`, `logic-backend-datalog/0.8.1`, `sat-protocol/0.7.1`, `sat-backend-cdcl/0.5.1`,
  with the newest version directory of whatever those ask for (`atomic-protocol`, `process-protocol`).
- **Ledger files** (`plan.md`, `notes.md`, `review.md`) are in
  `C:\Users\egao1\.cache\cl-workspace\team-solve\optimize-op7-9a1f\simplex\`, outside the repository.
- Other lanes run beside this one: touch no other folder, checkout or Lisp process. Do not push, open
  PRs, post issues or spawn agents. A denied permission: stop that operation and report it.
