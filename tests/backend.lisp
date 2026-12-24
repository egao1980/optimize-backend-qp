(in-package #:optimize-backend-qp/tests)

;;; optimize-backend-qp: what the backend declares, the load-time default,
;;; what SOLVE refuses before the backend runs, budget and statistics.

(defun nearest-problem ()
  "Minimise (x - 4)^2 + (y - 3)^2 on right: x <= 2, top: y <= 2 and
cap: x + y <= 5, both free. The free minimum (4 3) is outside; at (2 2)
the gradient is (-4 -2) = -4 (1 0) - 2 (0 1), CAP is slack (4 < 5): the
optimum is 4 + 1 = 5 at (2 2), with the duals -4 on RIGHT and -2 on TOP."
  (problem :variables '(x y)
           :constraints '((:constraint right (<= x 2))
                          (:constraint top (<= y 2))
                          (:constraint cap (<= (+ x y) 5)))
           :objective '(:minimize (+ (square (- x 4)) (square (- y 3))))))

(defun clash-problem ()
  "low: x >= 5 and high: x <= 3 cannot both hold, whatever the objective."
  (problem :variables '(x y)
           :constraints '((:constraint low (>= x 5))
                          (:constraint high (<= x 3))
                          (:constraint other (<= y 10)))
           :objective '(:minimize (+ (square x) (square y)))))

(defun drift-problem ()
  "Minimise (x - y)^2 - x - y on x, y >= 0: along (1 1) the square does not
change and the linear part falls for ever."
  (problem :variables '((x :lower 0) (y :lower 0))
           :objective '(:minimize (- (square (- x y)) x y))))

(defun shared-width-problem ()
  "Two panels share a width of 100; each wants 80, at :weak, squared: the
error of 60 is shared evenly, (50 50)."
  (problem :variables '((left :lower 0) (right :lower 0))
           :constraints '((:constraint width (= (+ left right) 100))
                          (:constraint wide-left (= left 80) :strength :weak)
                          (:constraint wide-right (= right 80) :strength :weak))
           :violation '((:weak :squared))))

;;; Capabilities and the load-time default

(deftest capabilities
  (ok (equal (backend-capabilities (new-backend))
             '(:linear :quadratic :exact :duals :certificate)))
  ;; strengths, :LEX and sessions are the protocol's on this backend: the
  ;; session it gets is the re-solving one, on that very backend
  (let* ((backend (new-backend))
         (session (make-session (shared-width-problem) :backend backend)))
    (ok (eq (session-backend session) backend))))

(deftest the-backend-is-a-qp-backend
  (ok (typep (make-instance 'qp-backend) 'qp-backend))
  (ok (equal (backend-capabilities (make-instance 'qp-backend))
             '(:linear :quadratic :exact :duals :certificate))))

(deftest loading-sets-the-default-backend
  ;; when *OPTIMIZE-BACKEND* is NIL
  (let ((*optimize-backend* nil))
    (reload-backend)
    (ok (typep *optimize-backend* 'qp-backend))
    (ok (eq (default-backend) *optimize-backend*))
    ;; so SOLVE and MAKE-SESSION need no :backend: minimise (x - 4)^2 on
    ;; x <= 3 is 1 at 3
    (let ((problem (problem :variables '(x)
                            :constraints '((<= x 3))
                            :objective '(:minimize (square (- x 4))))))
      (ok (eql (solution-objective (solve problem)) 1))
      (ok (typep (session-backend (make-session problem)) 'qp-backend))))
  ;; and only then: a backend that is already there stays
  (let* ((other (simplex))
         (*optimize-backend* other))
    (reload-backend)
    (ok (eq *optimize-backend* other))))

;;; Refused before the backend runs

(deftest-parametrize a-problem-that-is-not-convex-is-refused-before-the-backend-runs
    ((objective)
     :rows '(;; a saddle; on the row TIE it is x^2, convex on the region only
             ((:minimize (* x y)))
             ;; a convex function to maximise
             ((:maximize (square x)))
             ;; one square of the wrong sign among the right ones
             ((:minimize (- (+ (square x) (* 3 x)) (square y))))
             ((:maximize (- (* x y) (square x) x)))))
  (let* ((problem (problem :variables '((x :lower 0 :upper 1) (y :lower 0 :upper 1))
                           :constraints '((:constraint tie (= x y)))
                           :objective objective))
         (backend (counting))
         (condition (refusal (lambda () (solve problem :backend backend)))))
    (ok (equal (problem-requirements problem) '(:linear :quadratic :nonconvex)))
    (ok (typep condition 'optimize-non-convex))
    (ok (eq (optimize-unsupported-backend condition) backend))
    (ok (equal (optimize-unsupported-missing condition) '(:nonconvex)))
    (ok (eql (optimize-non-convex-objective condition) 0))
    ;; the direction is a witness: the quadratic part has the wrong sign
    ;; along it
    (let ((curvature (curvature-along (fourth (first (problem-objective-stages problem)))
                                      (optimize-non-convex-direction condition))))
      (ok (if (eq (first objective) :minimize)
              (minusp curvature)
              (plusp curvature))))
    ;; the backend was not asked
    (ok (zerop (counting-backend-calls backend)))
    ;; nor is it for a session
    (ok (typep (refusal (lambda () (make-session problem :backend backend)))
               'optimize-non-convex))
    (ok (zerop (counting-backend-calls backend)))))

(deftest a-problem-that-is-not-convex-is-refused
  (let ((saddle (problem :variables '(x y) :objective '(:minimize (* x y)))))
    (ok (signals (setf *sink* (solve saddle :backend (new-backend)))
            'optimize-non-convex))
    (ok (signals (setf *sink* (make-session saddle :backend (new-backend)))
            'optimize-non-convex))))

(deftest use-value-goes-on-with-a-convex-problem
  ;; minimise x y on the unit box is refused; x^2 + y^2 - x in its place is
  ;; -1/4 at (1/2 0)
  (let* ((saddle (problem :variables '((x :lower 0 :upper 1) (y :lower 0 :upper 1))
                          :objective '(:minimize (* x y))))
         (bowl (problem :variables '((x :lower 0 :upper 1) (y :lower 0 :upper 1))
                        :objective '(:minimize (- (+ (square x) (square y)) x))))
         (backend (counting))
         (seen 0)
         (solution (handler-bind ((optimize-non-convex
                                    (lambda (condition)
                                      (incf seen)
                                      (use-value bowl condition))))
                     (solve saddle :backend backend))))
    (ok (= seen 1))
    (ok (eq (solution-problem solution) bowl))
    (ok (eq (solution-status solution) :optimal))
    (ok (equal (solution-values solution) '((x . 1/2) (y . 0))))
    (ok (eql (solution-objective solution) -1/4))
    (ok (eq t (check-certificate bowl (solution-certificate solution))))
    (ok (= (counting-backend-calls backend) 1))))

(deftest integer-variables-are-refused-before-the-backend-runs
  (let* ((problem (problem :variables '((n :kind :integer :lower 0))
                           :objective '(:minimize (square (- n 1/2)))))
         (backend (counting))
         (condition (refusal (lambda () (solve problem :backend backend)))))
    (ok (typep condition 'optimize-unsupported))
    (ok (not (typep condition 'optimize-non-convex)))
    (ok (equal (optimize-unsupported-missing condition) '(:integer)))
    (ok (zerop (counting-backend-calls backend)))))

;;; Budget: a step is one iteration of the backend's main loop, and every
;;; solve takes at least one

(defun budget-problems ()
  "Problems of every status, quadratic and linear, with and without an
objective."
  (list (nearest-problem)
        (clash-problem)
        (drift-problem)
        (beale-problem)
        (problem :variables '(x))
        (constructed-problem :optimal 1 4 5 :squares 2)))

(deftest budget-zero-always-runs-out
  (dolist (problem (budget-problems))
    ;; no handler: the answer is :BUDGET, with nothing in it
    (let ((solution (answer problem :budget 0)))
      (ok (eq (solution-status solution) :budget))
      (ok (eq (solution-problem solution) problem))
      (ok (null (solution-values solution)))
      (ok (null (solution-objective solution)))
      (ok (null (solution-duals solution)))
      (ok (null (solution-certificate solution))))
    ;; a handler that declines sees one signal, of the budget given
    (multiple-value-bind (solution reported well-formed) (budget-run problem 0 nil)
      (ok (eq (solution-status solution) :budget))
      (ok (equal reported '(0)))
      (ok well-formed))))

(deftest budget-exceeded-is-signalled-not-an-error
  ;; SIGNAL, not ERROR: a handler for ERROR sees nothing, and with no
  ;; handler at all the solve returns
  (let ((errors 0))
    (ok (eq (solution-status (handler-bind ((error (lambda (condition)
                                                     (declare (ignore condition))
                                                     (incf errors))))
                               (answer (nearest-problem) :budget 0)))
            :budget))
    (ok (zerop errors)))
  (ok (signals (setf *sink* (answer (nearest-problem) :budget 0))
          'optimize-budget-exceeded)))

(deftest store-value-goes-on-to-the-answer
  (multiple-value-bind (solution reported well-formed) (budget-run (nearest-problem) 0 1000000)
    (ok (eq (solution-status solution) :optimal))
    (ok (equal (solution-values solution) '((x . 2) (y . 2))))
    (ok (eql (solution-objective solution) 5))
    (ok (equal (solution-duals solution) '((right . -4) (top . -2))))
    (ok (eq t (check-certificate (nearest-problem) (solution-certificate solution))))
    (ok (equal reported '(0)))
    (ok well-formed))
  (multiple-value-bind (solution reported) (budget-run (clash-problem) 0 1000000)
    (ok (eq (solution-status solution) :infeasible))
    (ok (equal reported '(0))))
  (multiple-value-bind (solution reported) (budget-run (drift-problem) 0 1000000)
    (ok (eq (solution-status solution) :unbounded))
    (ok (equal reported '(0)))))

(deftest-parametrize budget-counts-steps
    ((name) :rows '((nearest) (clash) (drift) (beale) (nothing) (constructed)))
  (let* ((problem (ecase name
                    (nearest (nearest-problem))
                    (clash (clash-problem))
                    (drift (drift-problem))
                    (beale (beale-problem))
                    (nothing (problem :variables '(x)))
                    (constructed (constructed-problem :optimal 1 4 5 :squares 2))))
         (unlimited (answer problem))
         (status (solution-status unlimited)))
    (ok (member status '(:optimal :infeasible :unbounded)))
    ;; allowed one step at a time, it runs out once per step
    (multiple-value-bind (solution reported well-formed) (budget-run problem 0 1)
      (let ((steps (length reported)))
        (ok (eq (solution-status solution) status))
        (ok (eql (solution-objective solution) (solution-objective unlimited)))
        (ok (>= steps 1))
        (ok well-formed)
        ;; a budget of exactly that many steps is enough
        (multiple-value-bind (solution reported) (budget-run problem steps nil)
          (ok (eq (solution-status solution) status))
          (ok (null reported)))
        ;; one below runs out, once
        (multiple-value-bind (solution reported) (budget-run problem (1- steps) nil)
          (ok (eq (solution-status solution) :budget))
          (ok (equal reported (list (1- steps)))))
        ;; and STORE-VALUE then goes on to the same answer
        (multiple-value-bind (solution reported) (budget-run problem (1- steps) 1)
          (ok (eq (solution-status solution) status))
          (ok (eql (solution-objective solution) (solution-objective unlimited)))
          (ok (= (length reported) 1))
          (expect-certified problem solution))))))

(deftest budget-goes-to-every-stage
  ;; a squared level is a stage of its own; a stage that runs out ends the
  ;; solve
  (let ((problem (shared-width-problem)))
    (let ((solution (answer problem :budget 0)))
      (ok (eq (solution-status solution) :budget))
      (ok (eq (solution-problem solution) problem))
      (ok (null (solution-values solution))))
    (multiple-value-bind (solution reported well-formed) (budget-run problem 0 1000000)
      (ok (eq (solution-status solution) :optimal))
      (ok (equal (solution-values solution) '((left . 50) (right . 50))))
      (ok (>= (length reported) 1))
      (ok well-formed))
    ;; and in a session: the update runs out, the next one goes on
    (let ((session (make-session problem :backend (new-backend))))
      (ok (equal (multiple-value-list (update session :budget 0)) '(nil :budget)))
      (ok (eq (session-status session) :budget))
      (ok (null (session-values session)))
      (ok (equal (multiple-value-list (update session))
                 '(((left nil 50) (right nil 50)) :optimal))))))

;;; Statistics: a plist about the last solve; :ITERATIONS is contract

(deftest statistics-of-a-solve
  (dolist (problem (list (nearest-problem)
                         (clash-problem)
                         (drift-problem)
                         (beale-problem)
                         (constructed-problem :optimal 1 12 16)
                         (constructed-problem :infeasible 1 12 16)
                         (constructed-problem :unbounded 1 12 16)
                         ;; nothing to do
                         (problem :variables '(x))))
    (let ((backend (new-backend)))
      (setf *sink* (solve problem :backend backend))
      (ok (statistics-shape-p (qp-backend-statistics backend))))))

(deftest statistics-are-there-after-every-solve
  ;; one backend, several solves, the stages and a session included
  (let ((backend (new-backend)))
    (dolist (problem (list (nearest-problem) (beale-problem) (shared-width-problem)
                           (clash-problem)))
      (setf *sink* (solve problem :backend backend))
      (ok (statistics-shape-p (qp-backend-statistics backend))))
    (let ((session (make-session (shared-width-problem) :backend backend)))
      (setf *sink* (update session))
      (ok (statistics-shape-p (qp-backend-statistics backend))))))
