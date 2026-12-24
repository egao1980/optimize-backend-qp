(in-package #:optimize-backend-qp/tests)

;;; optimize-backend-qp: what the tests share. Only exported symbols of
;;; optimize-protocol, its conformance system, optimize-backend-simplex and
;;; optimize-backend-qp are used.

(defun run-with-qp ()
  "Run the tests of this package, then the optimize-protocol conformance
suite on a QP-BACKEND. True only when both passed. The test-op of
optimize-backend-qp/tests calls this."
  (let ((own (rove:run-suite '#:optimize-backend-qp/tests))
        (conformance (run-conformance (make-instance 'qp-backend))))
    (and own conformance t)))

(defvar *backend-class* 'qp-backend
  "The class of the backend the tests run on: every test takes its backend
from NEW-BACKEND.")

(defvar *sink* nil
  "Where a test puts a value it does not need, so that the call is kept.")

(defun new-backend ()
  "A fresh backend under test."
  (make-instance *backend-class*))

(defun reference ()
  "A fresh reference backend: the oracle, for problems of a few variables."
  (make-instance 'reference-backend))

(defun simplex ()
  "A fresh simplex backend: the oracle for linear problems of any size."
  (make-instance 'simplex-backend))

(defun answer (problem &rest keys)
  "PROBLEM solved once by a fresh backend under test."
  (apply #'solve problem :backend (new-backend) keys))

(defun problem (&rest keys)
  "MAKE-PROBLEM, by a shorter name."
  (apply #'make-problem keys))

;;; Points

(defun names-of (problem)
  (mapcar #'variable-name (problem-variables problem)))

(defun stage-at (stage values)
  "The objective stage STAGE, (sense terms constant [quadratic]), at VALUES:
the constant, the linear part and the quadratic part, in which the
coefficient of x . y is the whole coefficient of that product."
  (destructuring-bind (sense terms constant &optional quadratic) stage
    (declare (ignore sense))
    (flet ((at (name) (cdr (assoc name values))))
      (+ constant
         (loop for (name . coefficient) in terms
               sum (* coefficient (at name)))
         (loop for ((x . y) . coefficient) in quadratic
               sum (* coefficient (at x) (at y)))))))

(defun objective-at (problem values)
  "What SOLUTION-OBJECTIVE must be at VALUES: NIL without an objective, a
number for a single one, a list of numbers for a :LEX one."
  (let ((stages (problem-objective-stages problem))
        (objective (problem-objective problem)))
    (cond ((null stages) nil)
          ((eq (first objective) :lex)
           (loop for stage in stages collect (stage-at stage values)))
          (t (stage-at (first stages) values)))))

(defun curvature-along (quadratic direction)
  "The quadratic part QUADRATIC, (((x . y) . coefficient) ...), along
DIRECTION, ((name . d) ...) with the zeros left out."
  (flet ((along (name) (or (cdr (assoc name direction)) 0)))
    (loop for ((x . y) . coefficient) in quadratic
          sum (* coefficient (along x) (along y)))))

;;; Answers of problems that require neither :STRENGTHS nor :LEX: each
;;; carries a certificate.

(defun expect-certified (problem solution)
  "SOLUTION answers PROBLEM with one of the three statuses, exactly, has the
shape of that status and carries a certificate of it that
CHECK-CERTIFICATE accepts: values and KKT duals, Farkas multipliers, or a
point and a ray."
  (let ((status (solution-status solution))
        (certificate (solution-certificate solution)))
    (ok (eq (solution-problem solution) problem))
    (ok (member status '(:optimal :infeasible :unbounded)))
    (ok (and (consp certificate) (eq (first certificate) status)))
    (ok (eq t (check-certificate problem certificate)))
    (ok (solution-exact-p solution))
    (cond ((eq status :optimal)
           (let ((values (solution-values solution)))
             (ok (equal (mapcar #'car values) (names-of problem)))
             (ok (every #'rationalp (mapcar #'cdr values)))
             (ok (eq t (problem-satisfied-p problem values)))
             (ok (eql (solution-objective solution) (objective-at problem values)))
             (ok (equal (getf (rest certificate) :values) values))
             (ok (equal (getf (rest certificate) :duals) (solution-duals solution)))))
          (t
           (ok (null (solution-values solution)))
           (ok (null (solution-objective solution)))
           (ok (null (solution-duals solution)))))
    solution))

(defun expect-answer (problem values objective &key (duals nil duals-p))
  "The backend finds PROBLEM :OPTIMAL at VALUES, its only optimal point (the
caller shows that by hand), with OBJECTIVE, and certifies it. DUALS, when
given, are the only dual solution: ((row-id . dual) ...) in row order, no
zeros."
  (let ((solution (answer problem)))
    (ok (eq (solution-status solution) :optimal))
    (ok (equal (solution-values solution) values))
    (ok (eql (solution-objective solution) objective))
    (when duals-p
      (ok (equal (solution-duals solution) duals)))
    (expect-certified problem solution)))

(defun expect-optimum (problem objective)
  "The backend finds PROBLEM :OPTIMAL with OBJECTIVE at some feasible point
and certifies it. For problems with more than one optimal point."
  (let ((solution (answer problem)))
    (ok (eq (solution-status solution) :optimal))
    (ok (eql (solution-objective solution) objective))
    (expect-certified problem solution)))

(defun expect-status (problem status)
  "The backend answers PROBLEM with STATUS, :INFEASIBLE or :UNBOUNDED, and
certifies it."
  (let ((solution (answer problem)))
    (ok (eq (solution-status solution) status))
    (expect-certified problem solution)))

;;; Answers of problems with strengths or a :LEX objective, which the
;;; protocol solves by stages through the backend: no duals and no
;;; certificate for :OPTIMAL.

(defun expect-staged-answer (problem values &key violations totals objective)
  "Through the protocol's stages the backend finds PROBLEM :OPTIMAL at
VALUES, its only optimal point (the caller shows that by hand), with the
VIOLATIONS of its soft rows, the TOTALS of its levels and OBJECTIVE;
exact, with neither duals nor a certificate."
  (let ((solution (answer problem)))
    (ok (eq (solution-status solution) :optimal))
    (ok (eq (solution-problem solution) problem))
    (ok (equal (solution-values solution) values))
    (ok (equal (solution-violations solution) violations))
    (ok (equal (problem-violation-totals problem (solution-values solution)) totals))
    (ok (equal (solution-objective solution) objective))
    (ok (solution-exact-p solution))
    (ok (null (solution-duals solution)))
    (ok (null (solution-certificate solution)))
    solution))

;;; Budget

(defun budget-run (problem budget allowance)
  "PROBLEM solved by a fresh backend under BUDGET. Each time the budget runs
out ALLOWANCE more steps are allowed with STORE-VALUE, or none when
ALLOWANCE is NIL. Three values: the solution; the budgets the condition
reported, first signal first; and true when every signal was an
OPTIMIZE-BUDGET-EXCEEDED that is not an ERROR and had a STORE-VALUE
restart in reach."
  (let ((reported '())
        (well-formed t))
    (values (handler-bind ((optimize-budget-exceeded
                             (lambda (condition)
                               (push (optimize-budget-exceeded-budget condition) reported)
                               (unless (and (not (typep condition 'error))
                                            (find-restart 'store-value condition))
                                 (setf well-formed nil))
                               (when allowance
                                 (store-value allowance condition)))))
              (answer problem :budget budget))
            (reverse reported)
            well-formed)))

;;; A backend that counts: whether SOLVE reached the backend at all

(defclass counting-backend ()
  ((inner :initarg :inner :reader counting-backend-inner)
   (calls :initform 0 :accessor counting-backend-calls))
  (:documentation "A backend that declares what INNER declares, hands every
problem to it and counts the calls of BACKEND-SOLVE."))

(defmethod backend-capabilities ((backend counting-backend))
  (backend-capabilities (counting-backend-inner backend)))

(defmethod backend-solve ((backend counting-backend) problem &key budget)
  (incf (counting-backend-calls backend))
  (backend-solve (counting-backend-inner backend) problem :budget budget))

(defun counting ()
  "A counting backend around a fresh backend under test."
  (make-instance 'counting-backend :inner (new-backend)))

(defun refusal (thunk)
  "The OPTIMIZE-UNSUPPORTED that calling THUNK signals, or NIL when it
returns."
  (handler-case (progn (funcall thunk) nil)
    (optimize-unsupported (condition) condition)))

;;; Statistics

(defun statistics-shape-p (statistics)
  "True when STATISTICS is a plist whose :ITERATIONS is a non-negative
integer. What else it holds is the backend's business."
  (and (listp statistics)
       (evenp (length statistics))
       (typep (getf statistics :iterations) '(integer 0))))

;;; Loading again

(defun reload-backend ()
  "Load the source files of optimize-backend-qp again, in the order of its
system, quietly. What loading the system does to *OPTIMIZE-BACKEND* is
thereby tested whatever was loaded first in this image."
  (handler-bind ((warning #'muffle-warning))
    (dolist (component (asdf:required-components
                        (asdf:find-system "optimize-backend-qp")
                        :other-systems nil
                        :component-type 'asdf:cl-source-file))
      (load (asdf:component-pathname component) :verbose nil :print nil))))
