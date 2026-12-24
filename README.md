# optimize-backend-simplex

[optimize-protocol](https://github.com/egao1980/optimize-protocol) backend: an exact rational simplex for linear problems, pure Lisp. No floats, no tolerance: `1/3` comes back as `1/3`.

**Status:** 0.1.0 (slice OP0, Track L). Brief: [cl-stack/docs/capabilities/optimize.md](https://github.com/egao1980/cl-stack/blob/main/docs/capabilities/optimize.md).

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

- Capabilities: `(:linear :exact :duals :certificate)`. Every `:optimal` answer has duals and a certificate, every `:infeasible` one Farkas multipliers, every `:unbounded` one a point and a ray; `optimize-protocol:check-certificate` checks them without the backend.
- Method: a condensed dictionary with one row per protocol row (bounds are rows, variables are free), no column splitting and no artificial variables. Feasibility by the smallest-index rule of Dutertre and de Moura, then primal simplex with Bland's rule. It terminates on degenerate problems (Beale's and Chvátal's cycling examples are in the tests).
- Budget: one step per simplex iteration, the final one included (`:budget`, `optimize-budget-exceeded`, `store-value`).
- Tests: optimize-protocol's conformance suite, plus the cycling examples, comparison with the reference backend on generated problems, and constructed problems up to 30 variables by 40 constraints with every certificate checked.
- Later slices: warm starts and sessions (OP1), integer variables (OP3).

## License

MIT, see [LICENSE](LICENSE).
