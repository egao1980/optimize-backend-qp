(in-package #:optimize-backend-qp/tests)

;;; Fixtures: Beale's cycling example, and convex problems constructed with
;;; a known status at sizes the reference backend cannot reach.

(defun beale-problem (&key (objective '(:minimize (+ (* -3/4 x1) (* 150 x2) (* -1/50 x3) (* 6 x4)))))
  "Beale's example (1955). Minimise -3/4 x1 + 150 x2 - 1/50 x3 + 6 x4 on
  r1: 1/4 x1 - 60 x2 - 1/25 x3 + 9 x4 <= 0
  r2: 1/2 x1 - 90 x2 - 1/50 x3 + 3 x4 <= 0
  r3: x3 <= 1,  x >= 0.
The origin is a degenerate vertex at which the textbook pivoting rule
cycles. The optimum is -1/20 at (1/25 0 1 0). There r2, r3 and the bounds
of x2 and x4 are tight and r1 is not (1/100 - 4/100 < 0): four independent
tight rows in four dimensions, so the point and the duals are unique. The
duals -3/2 on r2, -1/20 on r3, 15 on (:lower x2), 21/2 on (:lower x4) add
up to the objective: -3/2 (1/2 -90 -1/50 3) - 1/20 (0 0 1 0) + 15 (0 1 0 0)
+ 21/2 (0 0 0 1) = (-3/4 150 -1/50 6)."
  (make-problem
   :variables '((x1 :lower 0) (x2 :lower 0) (x3 :lower 0) (x4 :lower 0))
   :constraints '((:constraint r1 (<= (+ (* 1/4 x1) (* -60 x2) (* -1/25 x3) (* 9 x4)) 0))
                  (:constraint r2 (<= (+ (* 1/2 x1) (* -90 x2) (* -1/50 x3) (* 3 x4)) 0))
                  (:constraint r3 (<= x3 1)))
   :objective objective))

;;; Constructed problems. A linear congruential generator of our own: the
;;; same problems on every implementation.

(defun make-generator (seed)
  "A function of one argument N: the next pseudo-random integer in [0, N)."
  (let ((state (mod (+ (* 7919 seed) 104729) 2147483648)))
    (lambda (n)
      (setf state (mod (+ (* 1103515245 state) 12345) 2147483648))
      (mod (ash state -16) n))))

(defun numbered-symbol (prefix index)
  (intern (format nil "~A~D" prefix index) '#:optimize-backend-qp/tests))

(defun sum-form (coefficients names)
  "An expression for the sum of COEFFICIENTS times NAMES, zeros left out."
  (let ((terms (loop for coefficient in coefficients
                     for name in names
                     unless (zerop coefficient)
                       collect (if (= coefficient 1) name (list '* coefficient name)))))
    (cond ((null terms) 0)
          ((null (rest terms)) (first terms))
          (t (cons '+ terms)))))

(defun inner-product (coefficients numbers)
  (reduce #'+ (mapcar #'* coefficients numbers)))

(defun constructed-problem (kind seed variables constraints &key (squares (floor variables 2)))
  "A convex problem of VARIABLES variables V0, V1, ... and CONSTRAINTS rows
K0, K1, ... whose status is KIND by construction, and as second value a
witness. Its objective is a linear part plus SQUARES weighted squares of
linear forms under :minimize, minus them under :maximize; with SQUARES 0
the problem is linear.

Every row holds at a chosen integer point, with slack on most inequalities.

:OPTIMAL     every variable is boxed around the point: the region is not
             empty and bounded. The witness is the point, an alist.
:INFEASIBLE  two more rows, CLASH-LOW: g . v >= k and CLASH-HIGH:
             2 g . v <= 2 k - 1, contradict each other. The witness is the
             certificate: -2 on CLASH-LOW, 1 on CLASH-HIGH reads 0 <= -1.
:UNBOUNDED   a direction d is chosen first; each row gets the relation
             that the direction keeps, a variable is bounded only on the
             side the direction moves away from, every square is of a form
             d_j v_i - d_i v_j - t, which the direction does not change (no
             curvature along it), and the linear part improves along it.
             The witness is the certificate: the point and the direction."
  (let* ((next (make-generator seed))
         (names (loop for i below variables collect (numbered-symbol "V" i))))
    (flet ((pick (n) (funcall next n)))
      (let* ((point (loop repeat variables collect (- (pick 11) 5)))
             (direction (when (eq kind :unbounded)
                          (let ((d (loop repeat variables collect (- (pick 5) 2))))
                            (if (every #'zerop d) (cons 1 (rest d)) d))))
             (rows
               (loop for i below constraints
                     collect (let* ((coefficients (loop repeat variables
                                                        collect (if (zerop (pick 3))
                                                                    (- (pick 9) 4)
                                                                    0)))
                                    (at-point (inner-product coefficients point))
                                    (along (if direction
                                               (inner-product coefficients direction)
                                               0))
                                    (shape (pick 20))
                                    (relation (cond ((minusp along) '<=)
                                                    ((plusp along) '>=)
                                                    ((< shape 10) '<=)
                                                    ((< shape 17) '>=)
                                                    (t '=)))
                                    (slack (pick 7)))
                               (list :constraint (numbered-symbol "K" i)
                                     (list relation
                                           (sum-form coefficients names)
                                           (ecase relation
                                             (<= (+ at-point slack))
                                             (>= (- at-point slack))
                                             (= at-point)))))))
             (square-forms
               (loop repeat squares
                     collect (let* ((coefficients
                                      (if direction
                                          ;; d_j v_i - d_i v_j with d_i not 0
                                          (let* ((i (loop for i = (pick variables)
                                                          unless (zerop (nth i direction))
                                                            return i))
                                                 (j (mod (+ i 1 (pick (1- variables))) variables)))
                                            (loop for index below variables
                                                  collect (cond ((= index i) (nth j direction))
                                                                ((= index j) (- (nth i direction)))
                                                                (t 0))))
                                          (let ((sparse (loop repeat variables
                                                              collect (if (zerop (pick 4))
                                                                          (- (pick 7) 3)
                                                                          0)))
                                                (one (pick variables)))
                                            ;; never the zero form
                                            (if (every #'zerop sparse)
                                                (loop for index below variables
                                                      collect (if (= index one) 1 0))
                                                sparse))))
                                    (target (- (pick 9) 4))
                                    (weight (nth (pick 4) '(1 2 3 1/2)))
                                    (square (list 'square
                                                  (list '- (sum-form coefficients names) target))))
                               (if (= weight 1) square (list '* weight square)))))
             (linear-coefficients (loop repeat variables collect (- (pick 11) 5)))
             (minimize-p (zerop (pick 2))))
        (flet ((objective (minimize-p coefficients)
                 (let ((linear (sum-form coefficients names)))
                   (list (if minimize-p :minimize :maximize)
                         (cond ((null square-forms) linear)
                               (minimize-p (append (list '+) square-forms (list linear)))
                               (t (append (list '- linear) square-forms)))))))
          (ecase kind
            (:optimal
             (values
              (make-problem
               :variables (loop for name in names
                                for at in point
                                collect (list name :lower (- at 1 (pick 8))
                                                   :upper (+ at 1 (pick 8))))
               :constraints rows
               :objective (objective minimize-p linear-coefficients))
              (mapcar #'cons names point)))
            (:infeasible
             (let* ((g (let ((g (loop repeat variables collect (- (pick 7) 3))))
                         (if (every #'zerop g) (cons 1 (rest g)) g)))
                    (k (pick 9)))
               (values
                (make-problem
                 :variables (loop for name in names
                                  for at in point
                                  collect (case (pick 3)
                                            (0 name)
                                            (1 (list name :lower (- at (pick 8))))
                                            (t (list name :lower (- at 1 (pick 8))
                                                          :upper (+ at 1 (pick 8))))))
                 :constraints (append
                               rows
                               (list (list :constraint 'clash-low
                                           (list '>= (sum-form g names) k))
                                     (list :constraint 'clash-high
                                           (list '<=
                                                 (sum-form (mapcar (lambda (c) (* 2 c)) g) names)
                                                 (- (* 2 k) 1)))))
                 :objective (objective minimize-p linear-coefficients))
                (list :infeasible :multipliers '((clash-low . -2) (clash-high . 1))))))
            (:unbounded
             (let* ((gain (inner-product linear-coefficients direction))
                    ;; a linear part the direction changes
                    (coefficients (if (zerop gain) direction linear-coefficients))
                    (gain (inner-product coefficients direction)))
               (values
                (make-problem
                 :variables (loop for name in names
                                  for at in point
                                  for d in direction
                                  collect (let ((bound-p (zerop (pick 2))))
                                            (cond ((not bound-p) name)
                                                  ((plusp d) (list name :lower (- at (pick 4))))
                                                  ((minusp d) (list name :upper (+ at (pick 4))))
                                                  (t (list name :lower (- at 1 (pick 4))
                                                                :upper (+ at 1 (pick 4)))))))
                 :constraints rows
                 :objective (objective (minusp gain) coefficients))
                (list :unbounded
                      :values (mapcar #'cons names point)
                      :ray (mapcar #'cons names direction)))))))))))

(defun expect-constructed (kind seed variables constraints &rest keys)
  "The backend answers the problem constructed for KIND with that status
and certifies it; an :OPTIMAL answer is no worse than the point the
problem was built around."
  (multiple-value-bind (problem witness)
      (apply #'constructed-problem kind seed variables constraints keys)
    ;; the fixture is what it says
    (ecase kind
      (:optimal (ok (eq t (problem-satisfied-p problem witness))))
      ((:infeasible :unbounded) (ok (eq t (check-certificate problem witness)))))
    (let ((solution (answer problem)))
      (ok (eq (solution-status solution) kind))
      (expect-certified problem solution)
      (when (eq kind :optimal)
        (let ((at-witness (objective-at problem witness)))
          (ok (if (eq (first (problem-objective problem)) :minimize)
                  (<= (solution-objective solution) at-witness)
                  (>= (solution-objective solution) at-witness)))))
      solution)))
