(in-package #:optimize-backend-qp/tests)

;;; optimize-backend-qp: fixed problems. Every expected point, objective and
;;; dual is worked out by hand in the comment above it. Where a problem has
;;; more than one optimal point, or more than one dual solution, only what
;;; is unique is asserted, and the certificate is checked.
;;;
;;; Duals: with g the gradient of the objective at the optimum, the duals y
;;; satisfy sum y_i a_i = g; under :minimize y >= 0 on >= rows and y <= 0 on
;;; <= rows, under :maximize the reverse.

;;; A linear problem is a quadratic one

(deftest a-linear-problem
  ;; maximise 3 doors + 5 windows on doors <= 4, 2 windows <= 12,
  ;; 3 doors + 2 windows <= 18, both >= 0. The vertices are (0 0) 0,
  ;; (4 0) 12, (4 3) 27, (2 6) 36, (0 6) 30: 36 at (2 6). There PLANT-2 and
  ;; PLANT-3 are tight: (3 5) = y2 (0 2) + y3 (3 2) gives y3 = 1, y2 = 3/2.
  (expect-answer (problem :variables '((doors :lower 0) (windows :lower 0))
                          :constraints '((:constraint plant-1 (<= doors 4))
                                         (:constraint plant-2 (<= (* 2 windows) 12))
                                         (:constraint plant-3
                                          (<= (+ (* 3 doors) (* 2 windows)) 18)))
                          :objective '(:maximize (+ (* 3 doors) (* 5 windows))))
                 '((doors . 2) (windows . 6)) 36
                 :duals '((plant-2 . 3/2) (plant-3 . 1))))

(deftest beale-s-example-terminates
  ;; see BEALE-PROBLEM
  (expect-answer (beale-problem)
                 '((x1 . 1/25) (x2 . 0) (x3 . 1) (x4 . 0)) -1/20
                 :duals '((r2 . -3/2) (r3 . -1/20) ((:lower x2) . 15) ((:lower x4) . 21/2))))

(deftest beale-s-example-with-a-square
  ;; (x3 - 1)^2 is zero with a zero gradient at Beale's optimum and positive
  ;; elsewhere: the same point, objective and duals, now from a quadratic
  ;; objective whose quadratic part has rank 1, starting at the same
  ;; degenerate origin.
  (expect-answer (beale-problem
                  :objective '(:minimize (+ (* -3/4 x1) (* 150 x2) (* -1/50 x3) (* 6 x4)
                                          (square (- x3 1)))))
                 '((x1 . 1/25) (x2 . 0) (x3 . 1) (x4 . 0)) -1/20
                 :duals '((r2 . -3/2) (r3 . -1/20) ((:lower x2) . 15) ((:lower x4) . 21/2))))

(deftest no-objective-is-feasibility
  ;; any point of the region will do; there is no objective to report
  (let* ((problem (problem :variables '(x y)
                           :constraints '((:constraint enough (>= (+ x y) 2))
                                          (:constraint right (<= x 1)))))
         (solution (answer problem)))
    (ok (eq (solution-status solution) :optimal))
    (ok (null (solution-objective solution)))
    (ok (null (solution-duals solution)))
    (expect-certified problem solution))
  ;; nothing at all
  (let* ((problem (problem :variables '(x)))
         (solution (answer problem)))
    (ok (eq (solution-status solution) :optimal))
    (ok (null (solution-objective solution)))
    (expect-certified problem solution)))

;;; Free variables, bounds, equalities

(deftest free-variables
  ;; (x + 3)^2 + (y - 1)^2 is 0 at (-3 1): free variables take negative
  ;; values, and there is nothing to have a dual
  (expect-answer (problem :variables '(x y)
                          :objective '(:minimize (+ (square (+ x 3)) (square (- y 1)))))
                 '((x . -3) (y . 1)) 0
                 :duals '())
  ;; x^2 - x falls at 0 and is bounded all the same: 2x - 1 = 0 at 1/2,
  ;; 1/4 - 1/2 = -1/4
  (expect-answer (problem :variables '(x) :objective '(:minimize (- (square x) x)))
                 '((x . 1/2)) -1/4
                 :duals '())
  ;; the constant of the objective is part of it
  (expect-answer (problem :variables '(x) :objective '(:minimize (+ (square (- x 1)) 7)))
                 '((x . 1)) 7
                 :duals '()))

(deftest a-product-of-two-variables
  ;; x^2 + x y + y^2 - 3x: the coefficient of x y is the whole coefficient
  ;; of the product. The gradient (2x + y - 3, x + 2y) is 0 at x = -2y,
  ;; -3y = 3: (2 -1), where it is 4 - 2 + 1 - 6 = -3.
  (expect-answer (problem :variables '(x y)
                          :objective '(:minimize (+ (square x) (* x y) (square y) (* -3 x))))
                 '((x . 2) (y . -1)) -3
                 :duals '()))

(deftest bounds-are-rows
  ;; (x - 5)^2 + (y + 5)^2 on 0 <= x <= 2, -1 <= y <= 4: the nearest point
  ;; of the box to (5 -5) is the corner (2 -1), 9 + 16 = 25. The gradient
  ;; there is (2 (2 - 5), 2 (-1 + 5)) = (-6 8): -6 on (:upper x), a <= row,
  ;; and 8 on (:lower y), a >= row.
  (expect-answer (problem :variables '((x :lower 0 :upper 2) (y :lower -1 :upper 4))
                          :objective '(:minimize (+ (square (- x 5)) (square (+ y 5)))))
                 '((x . 2) (y . -1)) 25
                 :duals '(((:upper x) . -6) ((:lower y) . 8)))
  ;; the same with the free minimum inside the box: no dual
  (expect-answer (problem :variables '((x :lower 0 :upper 2) (y :lower -1 :upper 4))
                          :objective '(:minimize (+ (square (- x 1)) (square (- y 3)))))
                 '((x . 1) (y . 3)) 0
                 :duals '()))

(deftest equalities
  ;; x^2 + y^2 + z^2 on sum: x + y + z = 1 and same: x = y: the point of the
  ;; plane nearest to 0 is (1/3 1/3 1/3), which SAME holds anyway. 3/9 = 1/3.
  ;; The gradient (2/3 2/3 2/3) = 2/3 (1 1 1) + 0 (1 -1 0).
  (expect-answer (problem :variables '(x y z)
                          :constraints '((:constraint sum (= (+ x y z) 1))
                                         (:constraint same (= x y)))
                          :objective '(:minimize (+ (square x) (square y) (square z))))
                 '((x . 1/3) (y . 1/3) (z . 1/3)) 1/3
                 :duals '((sum . 2/3)))
  ;; two equalities in two unknowns leave one point whatever the objective:
  ;; total: x + y = 10, apart: x - y = 2 is (6 4), where (x - y)^2 + x is
  ;; 4 + 6 = 10. The gradient (2 (x - y) + 1, -2 (x - y)) = (5 -4) is
  ;; y1 (1 1) + y2 (1 -1) with y1 + y2 = 5, y1 - y2 = -4: 1/2 and 9/2.
  (expect-answer (problem :variables '(x y)
                          :constraints '((:constraint total (= (+ x y) 10))
                                         (:constraint apart (= (- x y) 2)))
                          :objective '(:minimize (+ (square (- x y)) x)))
                 '((x . 6) (y . 4)) 10
                 :duals '((total . 1/2) (apart . 9/2))))

(deftest redundant-rows
  ;; x^2 + y^2 on once: x + y = 2, twice: 2x + 2y = 4 (the same line) and
  ;; loose: x <= 10 (never tight): (1 1), 2. The gradient (2 2) is
  ;; y1 (1 1) + y2 (2 2) for every y1 + 2 y2 = 2: the duals are not unique.
  (expect-answer (problem :variables '(x y)
                          :constraints '((:constraint once (= (+ x y) 2))
                                         (:constraint twice (= (+ (* 2 x) (* 2 y)) 4))
                                         (:constraint loose (<= x 10)))
                          :objective '(:minimize (+ (square x) (square y))))
                 '((x . 1) (y . 1)) 2)
  ;; an inequality twice, and once more weaker: (x - 3)^2 on x <= 1 is 4 at 1
  (expect-answer (problem :variables '(x)
                          :constraints '((:constraint a (<= x 1))
                                         (:constraint b (<= (* 3 x) 3))
                                         (:constraint c (<= x 2)))
                          :objective '(:minimize (square (- x 3))))
                 '((x . 1)) 4))

(deftest constant-rows
  ;; rows without a variable that hold, 0 <= 1 and 3 = 3, change nothing:
  ;; x^2 on floor: x >= 2 is 4 at 2, with the dual 2x = 4. The bare rows
  ;; have their positions, 0 and 2, as ids.
  (expect-answer (problem :variables '(x)
                          :constraints '((<= 0 1)
                                         (:constraint floor (>= x 2))
                                         (= 3 3))
                          :objective '(:minimize (square x)))
                 '((x . 2)) 4
                 :duals '((floor . 4)))
  ;; one that does not hold, 1 <= 0, makes the problem infeasible, and is
  ;; the whole reason: its multiplier alone reads 0 <= -1
  (let* ((problem (problem :variables '(x)
                           :constraints '((:constraint floor (>= x 2))
                                          (:constraint never (<= 1 0)))
                           :objective '(:minimize (square x))))
         (solution (expect-status problem :infeasible)))
    (ok (equal (mapcar #'car (getf (rest (solution-certificate solution)) :multipliers))
               '(never)))))

;;; Degenerate optima: more tight rows than dimensions

(deftest several-active-rows-at-the-optimum
  ;; (x - 2)^2 + (y - 2)^2 on cap: x + y <= 2, right: x <= 1, top: y <= 1:
  ;; all three are tight at (1 1), the nearest point to (2 2): 2. The
  ;; gradient (-2 -2) is -2 CAP, or -2 RIGHT - 2 TOP, or a mixture.
  (expect-answer (problem :variables '(x y)
                          :constraints '((:constraint cap (<= (+ x y) 2))
                                         (:constraint right (<= x 1))
                                         (:constraint top (<= y 1)))
                          :objective '(:minimize (+ (square (- x 2)) (square (- y 2)))))
                 '((x . 1) (y . 1)) 2)
  ;; a pyramid's apex: four rows meet at (0 0 1) in three dimensions.
  ;; Maximise z - (x^2 + y^2) on z <= 1 - x, z <= 1 + x, z <= 1 - y,
  ;; z <= 1 + y: z <= 1 - |x|, 1 - |y|, so the objective is at most
  ;; 1 - |x| - x^2 <= 1, with equality only at the apex.
  (expect-answer (problem :variables '(x y z)
                          :constraints '((:constraint east (<= (+ z x) 1))
                                         (:constraint west (<= (- z x) 1))
                                         (:constraint north (<= (+ z y) 1))
                                         (:constraint south (<= (- z y) 1)))
                          :objective '(:maximize (- z (square x) (square y))))
                 '((x . 0) (y . 0) (z . 1)) 1)
  ;; a start that is already degenerate: every row is tight at the origin,
  ;; which is the optimum of x^2 + y^2 + x + y on x, y >= 0 and x + y >= 0:
  ;; the gradient (1 1) there is non-negative on every tight row
  (expect-answer (problem :variables '((x :lower 0) (y :lower 0))
                          :constraints '((:constraint both (>= (+ x y) 0))
                                         (:constraint twice (>= (+ (* 2 x) y) 0)))
                          :objective '(:minimize (+ (square x) (square y) x y)))
                 '((x . 0) (y . 0)) 0))

;;; Singular and zero quadratic parts

(deftest a-singular-quadratic-part
  ;; (x + y - 2)^2 has rank 1: every point of the line x + y = 2 is optimal
  (expect-optimum (problem :variables '(x y)
                           :objective '(:minimize (square (- (+ x y) 2))))
                  0)
  ;; the same with a region: on x, y in [0 1] only (1 1) reaches the line
  (expect-answer (problem :variables '((x :lower 0 :upper 1) (y :lower 0 :upper 1))
                          :objective '(:minimize (square (- (+ x y) 2))))
                 '((x . 1) (y . 1)) 0)
  ;; (x + y)^2 + y - x on x <= 3, y >= -1. Along (1 -1) the square does not
  ;; change and the linear part falls by 2, until y = -1 stops it. On
  ;; y = -1: (x - 1)^2 - 1 - x has the derivative 2 (x - 1) - 1 = 0 at
  ;; x = 3/2 < 3: 1/4 - 1 - 3/2 = -9/4 at (3/2 -1). The gradient there is
  ;; (2 (x + y) - 1, 2 (x + y) + 1) = (0 2): 2 on (:lower y).
  (expect-answer (problem :variables '((x :upper 3) (y :lower -1))
                          :objective '(:minimize (+ (square (+ x y)) (- y x))))
                 '((x . 3/2) (y . -1)) -9/4
                 :duals '(((:lower y) . 2)))
  ;; a variable the objective does not mention: z is anything in [0 4]
  (let* ((problem (problem :variables '(x (z :lower 0 :upper 4))
                           :objective '(:minimize (square (- x 1)))))
         (solution (expect-optimum problem 0)))
    (ok (eql (solution-value solution 'x) 1))))

(deftest a-direction-without-curvature
  ;; the same objective with both variables free: (1 -1) for ever
  (expect-status (problem :variables '(x y)
                          :objective '(:minimize (+ (square (+ x y)) (- y x))))
                 :unbounded)
  ;; x^2 - y: curved in x, a falling line in y
  (expect-status (problem :variables '(x y) :objective '(:minimize (- (square x) y)))
                 :unbounded)
  ;; a linear objective: maximise x + y on x - y <= 1, x, y >= 0
  (expect-status (problem :variables '((x :lower 0) (y :lower 0))
                          :constraints '((:constraint r (<= (- x y) 1)))
                          :objective '(:maximize (+ x y)))
                 :unbounded)
  ;; a row across the direction makes it :OPTIMAL: (x - y)^2 - x - y on
  ;; cap: x + y <= 4. With s = x + y the objective is (x - y)^2 - s >= -4,
  ;; with equality at x = y, s = 4: (2 2). The gradient
  ;; (2 (x - y) - 1, -2 (x - y) - 1) = (-1 -1) = -1 (1 1).
  (expect-answer (problem :variables '(x y)
                          :constraints '((:constraint cap (<= (+ x y) 4)))
                          :objective '(:minimize (- (square (- x y)) x y)))
                 '((x . 2) (y . 2)) -4
                 :duals '((cap . -1))))

;;; Maximising a concave objective

(deftest a-maximised-concave-objective
  ;; 6x + 4y - x^2 - 2y^2 - 2xy, both free. The gradient
  ;; (6 - 2x - 2y, 4 - 4y - 2x) is 0 at x = 3 - y, 4 - 4y - 6 + 2y = 0:
  ;; y = -1, x = 4, where it is 24 - 4 - 16 - 2 + 8 = 10.
  (expect-answer (problem :variables '(x y)
                          :objective '(:maximize (- (+ (* 6 x) (* 4 y))
                                                  (square x) (* 2 (square y)) (* 2 x y))))
                 '((x . 4) (y . -1)) 10
                 :duals '())
  ;; with y >= 0 the bound is tight: on y = 0, 6x - x^2 has its maximum 9 at
  ;; x = 3. The gradient at (3 0) is (0, 4 - 6) = (0 -2): -2 on (:lower y),
  ;; a >= row under :maximize (raising the bound lowers the maximum).
  (expect-answer (problem :variables '(x (y :lower 0))
                          :objective '(:maximize (- (+ (* 6 x) (* 4 y))
                                                  (square x) (* 2 (square y)) (* 2 x y))))
                 '((x . 3) (y . 0)) 9
                 :duals '(((:lower y) . -2)))
  ;; a <= row under :maximize has a dual >= 0: maximise -(x - 5)^2 on
  ;; x <= 2 is -9 at 2, with the gradient -2 (2 - 5) = 6
  (expect-answer (problem :variables '(x)
                          :constraints '((:constraint wall (<= x 2)))
                          :objective '(:maximize (- (square (- x 5)))))
                 '((x . 2)) -9
                 :duals '((wall . 6))))

;;; Infeasible problems: a Farkas certificate, whatever the objective

(deftest infeasible-is-an-answer
  ;; low: x >= 5 and high: x <= 3; OTHER has no part in it, and no
  ;; combination with a multiplier on OTHER cancels y
  (let ((solution (expect-status (clash-problem) :infeasible)))
    (ok (equal (mapcar #'car (getf (rest (solution-certificate solution)) :multipliers))
               '(low high))))
  ;; lower > upper is not a syntax error
  (let ((solution (expect-status (problem :variables '((x :lower 2 :upper 1) y)
                                          :objective '(:minimize (+ (square x) (square y))))
                                 :infeasible)))
    (ok (equal (mapcar #'car (getf (rest (solution-certificate solution)) :multipliers))
               '((:lower x) (:upper x)))))
  ;; two parallel equalities
  (expect-status (problem :variables '(x y)
                          :constraints '((:constraint one (= (+ x y) 1))
                                         (:constraint two (= (+ x y) 2)))
                          :objective '(:minimize (square (- x y))))
                 :infeasible)
  ;; without an objective, and with a linear one
  (expect-status (problem :variables '((x :lower 0) (y :lower 0))
                          :constraints '((:constraint below (<= (+ x y) -1))))
                 :infeasible)
  (expect-status (problem :variables '((x :lower 0) (y :lower 0))
                          :constraints '((:constraint below (<= (+ x y) -1)))
                          :objective '(:maximize x))
                 :infeasible)
  ;; infeasible comes before unbounded: the objective would fall for ever
  (expect-status (problem :variables '(x y)
                          :constraints '((:constraint low (>= x 5))
                                         (:constraint high (<= x 3)))
                          :objective '(:minimize (- (square x) y)))
                 :infeasible))

;;; Exactness

(deftest exact-thirds
  ;; x^2 + 2 y^2 on s: x + y = 1: (2x, 4y) is a multiple of (1 1) at
  ;; x = 2y, so (2/3 1/3), 4/9 + 2/9 = 2/3, with the dual 4/3
  (let ((solution (expect-answer (problem :variables '(x y)
                                          :constraints '((:constraint s (= (+ x y) 1)))
                                          :objective '(:minimize (+ (square x)
                                                                  (* 2 (square y)))))
                                 '((x . 2/3) (y . 1/3)) 2/3
                                 :duals '((s . 4/3)))))
    (ok (solution-exact-p solution))
    (ok (eql (solution-value solution 'x) 2/3))
    (ok (eql (solution-value solution 'y) 1/3)))
  ;; 3 x^2 - 2x: 6x - 2 = 0 at 1/3, 1/3 - 2/3 = -1/3
  (expect-answer (problem :variables '(x) :objective '(:minimize (- (* 3 (square x)) (* 2 x))))
                 '((x . 1/3)) -1/3
                 :duals '()))

(deftest floats-are-read-as-rationals
  ;; 0.5 and 0.25 are exact in binary: (x - 1/2)^2 + 1/4 x on x >= 0 has
  ;; 2 (x - 1/2) + 1/4 = 0 at x = 3/8: 1/64 + 3/32 = 7/64
  (let ((solution (expect-answer (problem :variables '((x :lower 0))
                                          :objective '(:minimize (+ (square (- x 0.5))
                                                                  (* 0.25 x))))
                                 '((x . 3/8)) 7/64
                                 :duals '())))
    (ok (solution-exact-p solution))))
