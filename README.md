# optimize-backend-simplex

[optimize-protocol](https://github.com/egao1980/optimize-protocol) backend: an exact rational simplex for linear problems, with branch and bound for integer and Boolean variables, pure Lisp. No floats, no tolerance: `1/3` comes back as `1/3`.

**Status:** 0.2.0 (slices OP0, OP1 and OP3, Track L). Needs optimize-protocol 0.5.0. Brief: [cl-stack/docs/capabilities/optimize.md](https://github.com/egao1980/cl-stack/blob/main/docs/capabilities/optimize.md).

Loading `optimize-backend-simplex` makes a `simplex-backend` the default `optimize-protocol:*optimize-backend*` when none is set.

```lisp
(asdf:load-system "optimize-backend-simplex")
(use-package :optimize-protocol)

(solve (make-problem :variables '((x :lower 0) (y :lower 0))
                     :constraints '((<= (+ x (* 2 y)) 14) (>= (- (* 3 x) y) 0) (<= (- x y) 2))
                     :objective '(:maximize (+ (* 3 x) (* 4 y)))))
;; => a solution: :OPTIMAL, x = 6, y = 4, objective 34, with duals and a certificate

(optimize-backend-simplex:simplex-backend-statistics *optimize-backend*)
;; => (:ITERATIONS n :PIVOTS n) of the last solve
```

- Capabilities: `(:linear :integer :exact :duals :certificate)`.
- Problems without integer variables: every `:optimal` answer has duals and a certificate, every `:infeasible` one Farkas multipliers, every `:unbounded` one a point and a ray; `optimize-protocol:check-certificate` checks them without the backend.
- Method: a condensed dictionary with one row per protocol row (bounds are rows, variables are free), no column splitting and no artificial variables. Feasibility by the smallest-index rule of Dutertre and de Moura, then primal simplex with Bland's rule. It terminates on degenerate problems (Beale's and Chvátal's cycling examples are in the tests).
- Constraints with strengths and `:lex` objectives are solved exactly through the protocol's stages, and `make-session` gives a re-solving session (each `update` is a fresh solve), with integer variables too. For an incremental session over real variables use [optimize-backend-cassowary](https://github.com/egao1980/optimize-backend-cassowary).

## Integer and Boolean variables

```lisp
(solve (make-problem :variables '((a :kind :boolean) (b :kind :boolean)
                                  (c :kind :boolean) (d :kind :boolean))
                     :constraints '((<= (+ (* 5 a) (* 7 b) (* 4 c) (* 3 d)) 14))
                     :objective '(:maximize (+ (* 8 a) (* 11 b) (* 6 c) (* 4 d)))))
;; => :OPTIMAL, b = c = d = 1, a = 0, objective 21

(optimize-backend-simplex:simplex-backend-nodes *optimize-backend*)
;; => 13, the relaxations solved
```

What an answer to a problem with integer variables carries:

| Answer | Carries |
|---|---|
| `:optimal`, the relaxation's optimum is an integer point | values, duals and the `:optimal` certificate: a full proof |
| `:optimal`, proven by search | values and the `(:feasible :values …)` certificate, which proves the point and not its optimality; no duals; `solution-bound` is the objective |
| `:feasible`, stopped with an integer point | the best point found, its `:feasible` certificate, and in `solution-bound` the best bound over the open nodes |
| `:budget`, stopped without one | the relaxation's bound when the root was solved and has an optimum, else no bound |
| `:infeasible`, the relaxation is infeasible | Farkas multipliers |
| `:infeasible`, found by search | no certificate |
| `:unbounded` | an integer point and the relaxation's ray |

There is no gap option and no tolerance. Whether a `:feasible` answer is good enough is for its purpose to say: see `optimize-protocol/acceptance`.

### The search

A node is one relaxation, solved exactly and from the start. The search is deterministic: the same problem gives the same tree, statistics and answer on every run (a `:time-limit` that stops it is the one exception).

- **Branching:** the integer variable whose value `v` has the fractional part nearest 1/2, the first declared of several; the children are `x <= floor(v)` and `x >= ceiling(v)`.
- **Selection:** depth first until the first integer point, the child on the side nearer `v` first and the lower one on a tie; then best bound first, ties to the deeper node, then the older.
- **Pruning:** a node that is infeasible, or whose bound is not better than the best integer point's objective. The comparison is exact.
- **No objective:** the first integer point ends the search.
- **Unbounded relaxation:** when its own point is not an integer point, the search goes on over the same rows without the objective. An integer point gives `:unbounded`, none gives `:infeasible`.

**Termination** is guaranteed when every integer variable is bounded. With unbounded ones the search may not end: `2x - 2y = 1` over free integers has no solution, and every node leaves another. Give such a problem one of the limits below.

### Three ways to stop early

| Limit | Counts | When it is reached |
|---|---|---|
| `:budget n` of `solve` | simplex iterations over all nodes, the final one of each included | signals `optimize-budget-exceeded`; `store-value` allows more and the same search goes on; unhandled, the solve stops |
| `(make-instance 'simplex-backend :node-limit n)` | nodes solved | the solve stops, no condition |
| `(make-instance 'simplex-backend :time-limit seconds)` | real time since the solve began | no further node is started, no condition; a node under way is finished |

A stopped solve answers `:feasible` or `:budget`, as in the table above. Both backend limits are NIL by default, are checked before every node, the first included, and hold for problems without integer variables too (one node). `:node-limit 0` and `:time-limit 0` solve nothing. A value that is not a non-negative integer (`:node-limit`) or real (`:time-limit`) is a `type-error`.

### Readers

- `(simplex-backend-statistics backend)`: `(:iterations n :pivots n)` of the last solve, summed over its nodes.
- `(simplex-backend-nodes backend)`: the relaxations the last solve solved to an answer, the root included; 1 for an answered problem without integer variables, 0 before the first solve. A node cut short by the budget is not counted.
- `(simplex-backend-node-limit backend)`, `(simplex-backend-time-limit backend)`: the limits, or NIL.

## Not built

- Quadratic objectives with integer variables: the backend does not declare `:quadratic`, so `solve` refuses them with `optimize-unsupported`.
- A dual simplex and warm starts: every node, and every `update` of a session, is solved from the start ([#3](https://github.com/egao1980/optimize-backend-simplex/issues/3), [#4](https://github.com/egao1980/optimize-backend-simplex/issues/4)).

## Tests

`(asdf:test-system "optimize-backend-simplex")`: optimize-protocol's conformance suites, plus the cycling examples, comparison with the reference backend on generated problems, constructed problems up to 30 variables by 40 constraints with every certificate checked, and for the search: hand-traced node counts, knapsacks and assignments, determinism, and every way to stop.

## License

MIT, see [LICENSE](LICENSE).
