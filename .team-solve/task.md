---
system: optimize-backend-simplex
test-system: optimize-backend-simplex/tests
brief: ../lane-cl-stack-optimize-op3-4e9a/docs/capabilities/optimize.md
---

# optimize-backend-simplex 0.2.0: integer variables by branch and bound

Queue item: https://github.com/egao1980/cl-stack/issues/1133 (slice OP3, the backend half).

Build what the brief's section `## OP3 contract: optimize-protocol 0.5.0, optimize-backend-simplex 0.2.0`
says under `### The backend: optimize-backend-simplex 0.2.0`, with `### Certificates for integer answers`
and the **Budget** rule of `### Rules`. The OP0 section (`### optimize-backend-simplex 0.1.0`, as built)
still holds for everything it says. Locked decisions in the brief stay locked. `tests/` is the
specification where the brief is silent.

## What to build

`simplex-backend` solves problems with `:integer` and `:boolean` variables by branch and bound over LP
relaxations, each solved by the exact simplex that is already in `src/simplex.lisp`.

- `backend-capabilities` becomes `(:linear :integer :exact :duals :certificate)`.
- A problem with no integer variable behaves exactly as in 0.1.1: same answers, statistics and budget law.
  Every 0.1.x test passes unchanged (one was changed by the contract: `capabilities`, the new list).
- A problem that requires `:integer` and `:quadratic` is still refused by `solve` (`optimize-unsupported`,
  missing `(:quadratic)`): do not declare `:quadratic`.
- Nodes are solved cold. No dual simplex, no start from a basis (issues #3 and #4 are not this slice).

### The search (the brief's rule, and how the tests read it)

- A **node** is one relaxation. It is solved when the search selects it. A node that waits (an open node)
  has the bound of its parent's relaxation.
- **Branching:** the integer variable whose value's fractional part is nearest 1/2; ties by declaration
  order. Children: `x <= floor(v)` and `x >= ceiling(v)`.
- **Selection:** depth first until the first incumbent, the child on the side nearer the fractional value
  first, a tie goes down; after an infeasible node, the newest open node. From the first incumbent on:
  best bound first; ties the deeper node, then the older.
- **Pruning is exact:** a node whose relaxation is infeasible, or whose bound (its own relaxation's, or
  the one it waits with) is not better than the incumbent's objective. No tolerance. No rounding of the
  objective.
- **No objective:** the first integer point ends the search.
- **An unbounded relaxation at the root:** when the root's own point is an integer point, the answer is
  `:unbounded` with it. Otherwise the same search over the same rows with no objective: an integer point
  gives `:unbounded` (that point, the root relaxation's ray), none gives `:infeasible` with no certificate.
- **Deterministic:** the same problem gives the same tree, statistics and answer on every run and on
  every backend instance. No clock, no random state, no hash-table order in any decision.

### Answers (through `make-solution`, never built by hand)

| Case | Answer |
|---|---|
| the root relaxation's optimum is an integer point | `:optimal`, `:values` and `:duals`: the `:optimal` certificate, as 0.1.x |
| an optimum proven by search | `:optimal`, `:values` only (no `:duals` argument): the `(:feasible :values …)` certificate, no duals; `solution-bound` is the objective |
| the root relaxation is infeasible | `:infeasible` with `:multipliers` (Farkas) |
| infeasible by search | `:infeasible`, no certificate |
| unbounded | `:unbounded` with an integer point and the relaxation's ray |
| stopped with an incumbent | `:feasible`, `:values`, `:bound` the best bound over the open nodes |
| stopped without one | `:budget`, `:bound` the root's bound when the root was solved and bounded, else none |

Every certificate must be accepted by `check-certificate`.

### Three ways to stop early

1. **The protocol's `:budget`** counts simplex iterations over all nodes, the unit of 0.1.0. Before an
   iteration that would pass it, `signal-budget-exceeded`; `store-value n` allows `n` more and the **same
   search** goes on (same tree, same answer, same totals as the search without a budget). Unhandled: the
   stopped answer of the table. A budget of exactly the iterations of the whole search is enough.
2. **`:node-limit n`** (initarg; NIL: none; a non-negative integer): at most `n` nodes are solved.
3. **`:time-limit seconds`** (initarg; NIL: none; a non-negative real): no node is started once that much
   real time has passed since the solve began. `:time-limit 0` solves nothing.

- Both limits are checked before a node is solved, the root included, signal nothing and apply to every
  solve, a problem without integer variables included (it is one node).
- `:node-limit 0` and `:time-limit 0` give `:budget` with no bound, 0 nodes and 0 iterations.
- A limit that covers the whole search changes nothing.
- A value that is neither NIL nor of the type above is a `type-error` from `make-instance`.
- Readers: `simplex-backend-node-limit`, `simplex-backend-time-limit`.
- There is **no gap option** and no tolerance of any kind. Whether a `:feasible` answer will do is the
  caller's purpose (`optimize-protocol/acceptance`).

### Statistics

- `(simplex-backend-statistics b)` keeps its 0.1.x shape, exactly `(:iterations n :pivots n)` (a 0.1.x test
  pins it), now summed over the nodes of the last solve.
- `(simplex-backend-nodes b)` (new, exported): the relaxations the last solve solved to an answer, the
  root included. 0 before the first solve, 1 for an answered problem without integer variables, a node
  cut short by the budget is not counted. A `type-error` for anything but a `simplex-backend`.

### Termination

Guaranteed when every integer variable is bounded. With unbounded integer variables the search may not
end (`2x - 2y = 1` over free integers); the three limits are the answer, and the README says so.

## Stubs in this commit

`src/package.lisp` exports the three new names. `src/simplex.lisp` has the slots `nodes`, `node-limit` and
`time-limit` with the two limit readers, and `simplex-backend-nodes`, which nothing sets yet. Replace or
keep them as the implementation needs; the exported names and what the tests ask of them are fixed.

## Rules

- **Exact rationals throughout.** No floats, no tolerance, no gap option. (A float `:time-limit` is a
  limit on the clock, not arithmetic on the problem.)
- **Public interface of optimize-protocol only**: what its package exports. Never `optimize-protocol::name`,
  `find-symbol` or its slots, tests included. A missing export is reported to the coordinator, not
  worked around.
- **No private copies of protocol code**: problems, rows, integrality (`problem-integral-p`,
  `problem-integer-variables`), solutions and certificates come from the protocol. A node's relaxation is
  the backend's own business (bounds on its dictionary, or a problem built with `make-problem`).
- **Conditions and restarts** (skill `cl-stack-conditions`): `check-type` and `type-error` for arguments,
  the protocol's `signal-budget-exceeded` / `store-value` for the budget, statuses as values. No private
  error dialect.
- Depends on `optimize-protocol` 0.5.0 or later and nothing else. No new dependencies. The test system
  also uses `optimize-protocol/conformance`, `optimize-protocol/acceptance`, `rove` and `rove-fixtures`.
- **README and version**: the `.asd` is at 0.2.0 already. Update `README.md`: integer and Boolean
  variables, what each kind of answer carries, the search rule, the three limits, the new readers,
  termination, and what is not built (QP nodes, warm starts).
- Do not edit `tests/`, this file or the brief. Do not delete or skip assertions.
- **Lisp files only through the `lisp-code` MCP server** (`source-outline`, `source-read`, `source-find-*`,
  `edit`). No generic read, search or edit tool on `.lisp` / `.asd`.
- **One named `lisp-image` connection** for the whole step; `repl-eval` for experiments, `repl-compile`
  for changed forms, no temporary driver scripts and no new process per change. Disconnect it and make
  sure its process is gone before returning.
- **Shell only through the workspace wrapper** `scripts/run_cmd` (`pwsh scripts/run_cmd.ps1 -- …` from the
  workspace root on Windows). Nothing bare.
- optimize-protocol 0.5.0 is built but may not be published yet: its worktree
  `../lane-optimize-protocol-optimize-op3-4e9a` goes in the image's source registry in place of 0.4.0.

## Measured with a throwaway prototype of the rule (contract check, 2026-12-25)

The whole test-op (488 tests of this package, then the protocol's conformance, both suites) took 59 s on
SBCL 2.6.11, Windows x86-64, with nodes solved cold through `make-problem`. Knapsacks of 20 to 30 items:
13 to 613 nodes, 2 000 to 32 000 iterations, 7 to 112 ms. A run of several minutes means something is
wrong with the search, not with the tests.
