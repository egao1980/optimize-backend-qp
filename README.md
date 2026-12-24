# optimize-backend-qp

A pure-Lisp backend of [optimize-protocol](https://github.com/egao1980/optimize-protocol) for convex quadratic problems, in exact rational arithmetic: no floats, no tolerance. Slice OP2 of the [optimize brief](https://github.com/egao1980/cl-stack/blob/main/docs/capabilities/optimize.md).

It minimises (or maximises) an objective of degree at most 2 on linear rows and bounds. A linear problem is a quadratic one, so it answers those too. Every answer can be checked without the backend: `check-certificate` accepts what it returns.

## API

Package `optimize-backend-qp`. Depends on `optimize-protocol` 0.3.0 and nothing else.

```lisp
(make-instance 'qp-backend)
(backend-capabilities b)   ; → (:linear :quadratic :exact :duals :certificate)
(qp-backend-statistics b)  ; → (:iterations n :phase-1 n :phase-2 n)
```

- `qp-backend` is used through the protocol: `(solve problem :backend b)`, `make-session`, `infeasible-core`.
- Loading the system sets `*optimize-backend*` to a `qp-backend` when it is NIL, and leaves another backend alone.
- `qp-backend-statistics` is a plist about the last solve on `b`. `:iterations` is the number of passes of the main loop, the unit of `:budget`. `:phase-1` of them looked for a feasible point and `:phase-2` minimised. All are 0 before the first solve. Through the protocol's stages it is the last stage.

### Answers

| Status | With |
|---|---|
| `:optimal` | values for every variable, duals, a certificate (the KKT conditions) |
| `:infeasible` | a Farkas certificate |
| `:unbounded` | a feasible point and a ray along which the objective improves and has no curvature |
| `:budget` | nothing: the budget ran out and no handler allowed more steps |

Statuses are values. The only condition the backend signals is the protocol's `optimize-budget-exceeded`, through `signal-budget-exceeded`, with its `store-value` restart.

### What it takes

A quadratic part that is singular or zero, free variables, bounds, equalities, redundant rows, rows without variables (true or false), degenerate points, a problem with no objective (a feasibility problem), `:maximize` of a concave objective.

Strengths, squared levels, `:lex` objectives and sessions reach it through the protocol (stages, the re-solving session). Problems that are not convex and integer variables are refused by `solve` before the backend runs.

## Example

Minimise (x - 4)² + (y - 3)² on x <= 2, y <= 2, x + y <= 5:

```lisp
(asdf:load-system "optimize-backend-qp")
(use-package '(:optimize-protocol :optimize-backend-qp))

(defvar *backend* (make-instance 'qp-backend))
(defvar *problem*
  (make-problem :variables '(x y)
                :constraints '((:constraint right (<= x 2))
                               (:constraint top (<= y 2))
                               (:constraint cap (<= (+ x y) 5)))
                :objective '(:minimize (+ (square (- x 4)) (square (- y 3))))))
(defvar *solution* (solve *problem* :backend *backend*))

(solution-status *solution*)      ; → :OPTIMAL
(solution-values *solution*)      ; → ((X . 2) (Y . 2))
(solution-objective *solution*)   ; → 5
(solution-duals *solution*)       ; → ((RIGHT . -4) (TOP . -2))
(check-certificate *problem* (solution-certificate *solution*))  ; → T
(qp-backend-statistics *backend*) ; → (:ITERATIONS 3 :PHASE-1 0 :PHASE-2 3)
```

An objective that falls for ever along a direction without curvature:

```lisp
(solution-certificate
 (solve (make-problem :variables '(x y)
                      :constraints '((>= x 0) (>= y 0))
                      :objective '(:minimize (- (square (- x y)) x y)))
        :backend *backend*))
;; → (:UNBOUNDED :VALUES ((X . 0) (Y . 0)) :RAY ((X . 1) (Y . 1)))
```

## Method

A primal active-set method. Every bound is a row and every row is oriented to `a · x >= b`. The working set is a list of rows that are tight at the current point and have independent normals. With `g` the gradient and `Z` a basis of the directions that keep the working rows tight, each pass does one of three things:

- `Z'g = 0`: the point is stationary. An inequality with a negative multiplier leaves the working set. When there is none the point is optimal and the multipliers are the duals.
- `Z'HZ u = -Z'g` has a solution: a Newton step along `Zu`, at most to the minimum on the working rows.
- It has none: `Z` holds a direction without curvature along which the objective falls. The step goes to the first row that blocks it. When no row does, the problem is unbounded and that direction is the ray.

A row that blocks a step joins the working set. Both choices are by least index (the row that enters among those of the smallest ratio, the inequality that leaves), which rules out cycling at degenerate points whatever the quadratic part: the argument is in `src/active-set.lisp`.

A feasible starting point comes from the same loop on an elastic problem (minimise `t` on `a · x + t >= b`, `t >= 0`). A minimum above 0 means the problem is infeasible, and its multipliers are the Farkas certificate. The origin is used when it is feasible.

All arithmetic is on Lisp rationals, by Gauss-Jordan elimination with exact zero tests.

## Limits

- Exact only: no doubles, no tolerances. Numbers grow with the problem. The intended size is tens of variables and rows (the tests go to 20 variables and 70 rows).
- Dense linear algebra, recomputed at every pass: no factor updates, no warm start.
- No sessions, `:strengths` or `:lex` of its own: the protocol provides them.

## Tests

```lisp
(asdf:test-system "optimize-backend-qp")
```

runs the backend's Rove tests and then the protocol's conformance suite on a `qp-backend`.

## Changelog

### 0.1.0

- `qp-backend`: convex quadratic and linear problems over exact rationals, with duals, KKT, Farkas and ray certificates.
- `qp-backend-statistics`.
- Budget: one step per pass of the main loop, at least one per solve.
