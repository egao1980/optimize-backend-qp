(in-package #:optimize-backend-qp/tests)

;;; optimize-backend-qp: least squares, worked out by hand. A fit of a line
;;; and even spacing are quadratic objectives the backend is given as they
;;; are; a width shared by squared wishes reaches it through the protocol's
;;; stages, and through the re-solving session.

;;; A line through points

(defun line-objective (points)
  "The sum over POINTS, ((t . y) ...), of (a + b t - y)^2, to minimise."
  (list :minimize
        (cons '+ (loop for (at . y) in points
                       collect `(square (- (+ a (* ,at b)) ,y))))))

(defun four-points ()
  "(0 1) (1 3) (2 4) (3 4): n = 4, sum t = 6, sum t^2 = 14, sum y = 12,
sum t y = 0 + 3 + 8 + 12 = 23, sum y^2 = 1 + 9 + 16 + 16 = 42."
  '((0 . 1) (1 . 3) (2 . 4) (3 . 4)))

(deftest a-line-through-four-points
  ;; the normal equations: b = (n sum ty - sum t sum y) / (n sum t^2 -
  ;; (sum t)^2) = (92 - 72) / (56 - 36) = 1, a = (sum y - b sum t) / n =
  ;; 6/4 = 3/2. The line 3/2 + t passes the points at 3/2, 5/2, 7/2, 9/2:
  ;; residuals 1/2, -1/2, -1/2, 1/2, so the sum of squares is 1.
  (expect-answer (problem :variables '(a b) :objective (line-objective (four-points)))
                 '((a . 3/2) (b . 1)) 1
                 :duals '()))

(deftest a-line-through-three-points
  ;; (0 0) (1 1) (2 1): n = 3, sum t = 3, sum t^2 = 5, sum y = 2, sum ty = 3.
  ;; b = (9 - 6) / (15 - 9) = 1/2, a = (2 - 3/2) / 3 = 1/6. Residuals 1/6,
  ;; 1/6 + 1/2 - 1 = -1/3, 1/6 + 1 - 1 = 1/6: 1/36 + 4/36 + 1/36 = 1/6.
  (expect-answer (problem :variables '(a b)
                          :objective (line-objective '((0 . 0) (1 . 1) (2 . 1))))
                 '((a . 1/6) (b . 1/2)) 1/6
                 :duals '()))

(deftest a-line-through-the-origin
  ;; the four points with origin: a = 0. Then b = sum ty / sum t^2 = 23/14
  ;; and the sum of squares is sum y^2 - (sum ty)^2 / sum t^2 = 42 - 529/14
  ;; = 59/14. The gradient in a is 2 sum (b t - y) = 2 (6 b - 12) =
  ;; 2 (138/14 - 12) = -30/7, in b it is 0: the dual of ORIGIN is -30/7 (a
  ;; larger intercept would fit better).
  (expect-answer (problem :variables '(a b)
                          :constraints '((:constraint origin (= a 0)))
                          :objective (line-objective (four-points)))
                 '((a . 0) (b . 23/14)) 59/14
                 :duals '((origin . -30/7))))

(deftest a-line-with-a-bounded-slope
  ;; the four points with b <= 1/2: the free slope 1 is outside, so
  ;; b = 1/2 and a = (sum y - b sum t) / n = (12 - 3) / 4 = 9/4. Residuals
  ;; 9/4 - 1 = 5/4, 11/4 - 3 = -1/4, 13/4 - 4 = -3/4, 15/4 - 4 = -1/4:
  ;; (25 + 1 + 9 + 1) / 16 = 9/4. The gradient in b is 2 sum t (residual) =
  ;; 2 (0 - 1/4 - 6/4 - 3/4) = -5, the dual of (:upper b).
  (expect-answer (problem :variables '(a (b :upper 1/2))
                          :objective (line-objective (four-points)))
                 '((a . 9/4) (b . 1/2)) 9/4
                 :duals '(((:upper b) . -5))))

;;; Even spacing

(defun spacing-objective ()
  "Three points between 0 and 12: the sum of the squares of the four gaps."
  '(:minimize (+ (square x1) (square (- x2 x1)) (square (- x3 x2)) (square (- 12 x3)))))

(deftest even-spacing
  ;; the gaps add up to 12, so the sum of their squares is least when they
  ;; are equal: 3 6 9, 4 * 9 = 36
  (expect-answer (problem :variables '(x1 x2 x3) :objective (spacing-objective))
                 '((x1 . 3) (x2 . 6) (x3 . 9)) 36
                 :duals '())
  ;; two points between 0 and 10: thirds. 3 * (10/3)^2 = 100/3.
  (expect-answer (problem :variables '(p q)
                          :objective '(:minimize (+ (square p) (square (- q p))
                                                  (square (- 10 q)))))
                 '((p . 10/3) (q . 20/3)) 100/3
                 :duals '()))

(deftest even-spacing-around-a-fixed-point
  ;; late: x2 >= 8 pins the middle point: each side is spaced evenly on its
  ;; own, 4 8 10, 16 + 16 + 4 + 4 = 40. The gradient in x2 is
  ;; 2 (x2 - x1) - 2 (x3 - x2) = 8 - 4 = 4, in x1 and x3 it is 0.
  (expect-answer (problem :variables '(x1 x2 x3)
                          :constraints '((:constraint late (>= x2 8)))
                          :objective (spacing-objective))
                 '((x1 . 4) (x2 . 8) (x3 . 10)) 40
                 :duals '((late . 4)))
  ;; a row that is not in the way changes nothing
  (expect-answer (problem :variables '(x1 x2 x3)
                          :constraints '((:constraint late (>= x2 5)))
                          :objective (spacing-objective))
                 '((x1 . 3) (x2 . 6) (x3 . 9)) 36
                 :duals '()))

;;; A width shared by squared wishes, through the protocol's stages

(defun columns-problem (&key (weight-c 1) (lower-a 0))
  "Three columns share a width of 90; each wants 60, at :weak, squared; the
wish of C has WEIGHT-C. The errors add up to 180 - 90 = 90."
  (problem :variables `((a :lower ,lower-a) (b :lower 0) (c :lower 0))
           :constraints `((:constraint width (= (+ a b c) 90))
                          (:constraint wide-a (= a 60) :strength :weak)
                          (:constraint wide-b (= b 60) :strength :weak)
                          (:constraint wide-c (= c 60) :strength (:weak ,weight-c)))
           :violation '((:weak :squared))))

(deftest a-width-shared-evenly
  ;; equal weights: equal errors, 30 each; 3 * 900 = 2700
  (let ((problem (columns-problem)))
    (ok (equal (problem-requirements problem) '(:linear :strengths :quadratic)))
    (expect-staged-answer problem '((a . 30) (b . 30) (c . 30))
                          :violations '((wide-a . 30) (wide-b . 30) (wide-c . 30))
                          :totals '(0 0 2700))))

(deftest a-width-shared-by-weights
  ;; weights 1 1 2: the errors are in proportion 1 : 1 : 1/2 and add up to
  ;; 90: 36 36 18, so 24 24 42. 1296 + 1296 + 2 * 324 = 3240.
  (expect-staged-answer (columns-problem :weight-c 2) '((a . 24) (b . 24) (c . 42))
                        :violations '((wide-a . 36) (wide-b . 36) (wide-c . 18))
                        :totals '(0 0 3240))
  ;; with a >= 30 the first column cannot give that much: a = 30, and b and
  ;; c share the other 60 with errors 1 : 1/2 that add up to 60: 40 and 20.
  ;; 900 + 1600 + 2 * 400 = 3300.
  (expect-staged-answer (columns-problem :weight-c 2 :lower-a 30)
                        '((a . 30) (b . 20) (c . 40))
                        :violations '((wide-a . 30) (wide-b . 40) (wide-c . 20))
                        :totals '(0 0 3300))
  ;; two panels in 100 that want 70 each, the right one twice as much:
  ;; errors 1 : 1/2 that add up to 40, 80/3 and 40/3. 6400/9 + 2 * 1600/9 =
  ;; 3200/3. :SQUARED makes every level squared.
  (expect-staged-answer (problem :variables '((left :lower 0) (right :lower 0))
                                 :constraints '((:constraint width (= (+ left right) 100))
                                                (:constraint wide-left (= left 70)
                                                 :strength :weak)
                                                (:constraint wide-right (= right 70)
                                                 :strength (:weak 2)))
                                 :violation :squared)
                        '((left . 130/3) (right . 170/3))
                        :violations '((wide-left . 80/3) (wide-right . 40/3))
                        :totals '(0 0 3200/3)))

(deftest an-absolute-level-over-a-squared-one
  ;; three columns of at least 10 in 120. :strong and :medium are absolute,
  ;; :weak is squared. narrow: a <= 20 at :strong holds. roomy: a >= 30 at
  ;; :medium cannot: its error is least, 10, at a = 20, which fixes a. At
  ;; :weak every column wants 40, c four times as much: a misses by 20
  ;; whatever happens, b + c = 100 leaves errors that add up to 20 in
  ;; proportion 1 : 1/4, 16 and 4: b = 56, c = 44. The totals: 0, 10 (an
  ;; amount), 400 + 256 + 4 * 16 = 720 (squares).
  (let ((problem (problem :variables '((a :lower 10) (b :lower 10) (c :lower 10))
                          :constraints '((:constraint width (= (+ a b c) 120))
                                         (:constraint narrow (<= a 20) :strength :strong)
                                         (:constraint roomy (>= a 30) :strength :medium)
                                         (:constraint wide-a (= a 40) :strength :weak)
                                         (:constraint wide-b (= b 40) :strength :weak)
                                         (:constraint wide-c (= c 40) :strength (:weak 4)))
                          :violation '((:weak :squared)))))
    (ok (equal (problem-violation problem)
               '((:strong . :absolute) (:medium . :absolute) (:weak . :squared))))
    (expect-staged-answer problem '((a . 20) (b . 56) (c . 44))
                          :violations '((roomy . 10) (wide-a . 20) (wide-b . 16) (wide-c . 4))
                          :totals '(0 10 720))))

(deftest a-quadratic-objective-in-lex
  ;; first x + y on enough: x + y >= 4: 4, on the whole edge. Then
  ;; (x - 3)^2 + y^2 on that edge: with y = 4 - x, 2 (x - 3) - 2 (4 - x) = 0
  ;; at x = 7/2: (7/2 1/2), 1/4 + 1/4 = 1/2.
  (expect-staged-answer (problem :variables '(x y)
                                 :constraints '((:constraint enough (>= (+ x y) 4)))
                                 :objective '(:lex (:minimize (+ x y))
                                              (:minimize (+ (square (- x 3)) (square y)))))
                        '((x . 7/2) (y . 1/2))
                        :violations '()
                        :totals '(0 0 0)
                        :objective '(4 1/2)))

;;; A re-solving session with a squared level: the required width changes

(defun set-width (session width)
  "Replace the required row WIDTH of SESSION: the panels now add up to WIDTH."
  (ok (eq t (remove-constraint session 'width)))
  (ok (eq (add-constraint session `(:constraint width (= (+ left right) ,width)))
          'width)))

(defun updated (session)
  "What UPDATE returns, as a list: (delta status)."
  (multiple-value-list (update session)))

(deftest a-session-whose-required-width-changes
  ;; two panels; each wants 80 at :weak, squared, the right one three times
  ;; as much: the errors are in proportion 1 : 1/3
  (let* ((backend (new-backend))
         (session (make-session
                   (problem :variables '((left :lower 0) (right :lower 0))
                            :constraints '((:constraint width (= (+ left right) 100))
                                           (:constraint wide-left (= left 80)
                                            :strength :weak)
                                           (:constraint wide-right (= right 80)
                                            :strength (:weak 3)))
                            :violation '((:weak :squared)))
                   :backend backend)))
    (flet ((violations ()
             (problem-violations (session-problem session) (session-values session)))
           (totals ()
             (problem-violation-totals (session-problem session) (session-values session))))
      (ok (eq (session-backend session) backend))
      (ok (null (session-status session)))
      ;; 100: the errors add up to 60: 45 and 15. 2025 + 3 * 225 = 2700.
      (ok (equal (updated session) '(((left nil 35) (right nil 65)) :optimal)))
      (ok (equal (session-values session) '((left . 35) (right . 65))))
      (ok (equal (violations) '((wide-left . 45) (wide-right . 15))))
      (ok (equal (totals) '(0 0 2700)))
      ;; nothing changed: an empty delta
      (ok (equal (updated session) '(nil :optimal)))
      ;; 140: 20 to share, 15 and 5. 225 + 3 * 25 = 300.
      (set-width session 140)
      (ok (equal (updated session) '(((left 35 65) (right 65 75)) :optimal)))
      (ok (equal (violations) '((wide-left . 15) (wide-right . 5))))
      (ok (equal (totals) '(0 0 300)))
      ;; 160: both wishes are met
      (set-width session 160)
      (ok (equal (updated session) '(((left 65 80) (right 75 80)) :optimal)))
      (ok (null (violations)))
      (ok (equal (totals) '(0 0 0)))
      ;; 200: 40 too much, shared the same way: 30 and 10 above the wish.
      ;; 900 + 3 * 100 = 1200.
      (set-width session 200)
      (ok (equal (updated session) '(((left 80 110) (right 80 90)) :optimal)))
      (ok (equal (violations) '((wide-left . 30) (wide-right . 10))))
      (ok (equal (totals) '(0 0 1200)))
      ;; a width below 0 cannot be: the last layout stays, and the core
      ;; names the width and both lower bounds
      (set-width session -10)
      (ok (equal (updated session) '(nil :infeasible)))
      (ok (eq (session-status session) :infeasible))
      (ok (equal (session-values session) '((left . 110) (right . 90))))
      (ok (equal (multiple-value-list (session-infeasible-core session))
                 '((width (:lower left) (:lower right)) t)))
      ;; back to 100: the first layout again
      (set-width session 100)
      (ok (equal (updated session) '(((left 110 35) (right 90 65)) :optimal)))
      (ok (eq (session-status session) :optimal))
      ;; the problem as it stands kept its violation
      (ok (equal (problem-violation (session-problem session))
                 '((:strong . :absolute) (:medium . :absolute) (:weak . :squared)))))))
