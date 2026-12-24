(in-package #:optimize-backend-qp)

;;; optimize-backend-qp 0.1.0: a primal active-set method for convex
;;; quadratic problems, in exact rational arithmetic.
;;;
;;; The protocol's normal form is kept: every variable is free and every bound
;;; is a row. Row i, a_i . x REL b_i, is oriented to s_i a_i . x >= s_i b_i
;;; (s_i = -1 on <=, +1 on >= and =), and :MAXIMIZE is the minimisation of the
;;; negated objective (the sense sign), so one loop (active-set.lisp) does all
;;; the work, in two phases under one count of steps:
;;;
;;;   1. a feasible point: minimise t on a_i . x + t >= b_i for every oriented
;;;      row (and the reverse row for an equality) and t >= 0, from the origin
;;;      with t the largest violation. A minimum above 0 is the answer
;;;      :INFEASIBLE and its multipliers are the Farkas certificate. Skipped
;;;      when the origin satisfies every row.
;;;   2. the objective, from that point, with the independent equalities as
;;;      the working set. The multipliers of the last working set are the
;;;      duals (the KKT conditions); a ray comes with its point.
;;;
;;; A row without variables is settled before the loop: a true one never
;;; binds, a false one is the whole infeasibility.

(defclass qp-backend ()
  ((statistics :initform (list :iterations 0 :phase-1 0 :phase-2 0)
               :accessor backend-statistics
               :documentation "The plist QP-BACKEND-STATISTICS returns."))
  (:documentation
   "A backend of optimize-protocol for convex quadratic problems, in exact
rational arithmetic: no floats, no tolerance. Linear problems are quadratic
ones. It answers with values and duals, Farkas multipliers, or a point and a
ray without curvature."))

(defmethod backend-capabilities ((backend qp-backend))
  (list :linear :quadratic :exact :duals :certificate))

(defgeneric qp-backend-statistics (backend)
  (:documentation
   "A plist about the last solve on BACKEND: (:iterations n :phase-1 n
:phase-2 n). :ITERATIONS is the number of passes of the main loop, the
budget's steps, a non-negative integer; :PHASE-1 of them looked for a
feasible point, :PHASE-2 minimised. All 0 before the first solve. A fresh
list.")
  (:method ((backend qp-backend))
    (copy-list (backend-statistics backend))))

;;; The problem as matrices

(defun variable-index (names)
  "A table from each of NAMES, a vector, to its position."
  (let ((index (make-hash-table :test #'equal :size (max 1 (length names)))))
    (dotimes (j (length names) index)
      (setf (gethash (svref names j) index) j))))

(defun problem-row-matrices (problem index n)
  "The rows of PROBLEM that have a variable, oriented to a . x >= b. Five
values, vectors by row: the ids, the signs (-1 for a <= row, which is
negated), the normals, the right-hand sides and whether the row is an
equality. A sixth when a row without variables is false: (id . y), its
Farkas certificate."
  (let ((ids '()) (signs '()) (normals '()) (bounds '()) (fixed '())
        (contradiction nil))
    (loop for (id relation terms rhs) in (problem-rows problem)
          for sign = (if (eq relation '<=) -1 1)
          for normal = (make-array n :initial-element 0)
          do (loop for (name . coefficient) in terms
                   do (incf (svref normal (gethash name index)) (* sign coefficient)))
             (cond ((notevery #'zerop normal)
                    (push id ids)
                    (push sign signs)
                    (push normal normals)
                    (push (* sign rhs) bounds)
                    (push (eq relation '=) fixed))
                   (contradiction)
                   ((eq relation '=)
                    (unless (zerop rhs)
                      (setf contradiction (cons id (- (signum rhs))))))
                   ((plusp (* sign rhs))
                    (setf contradiction (cons id (- sign))))))
    (flet ((vector-of (list) (coerce (nreverse list) 'simple-vector)))
      (values (vector-of ids) (vector-of signs) (vector-of normals)
              (vector-of bounds) (vector-of fixed) contradiction))))

(defun problem-objective-matrices (problem index n)
  "The objective of PROBLEM as a minimisation. Three values: the sense sign
(-1 under :MAXIMIZE, whose objective is negated), the linear part c and the
Hessian H (H_xx = 2 q_xx, H_xy = q_xy), a vector of rows, or NIL when there
is no quadratic term. No objective is the minimisation of 0."
  (multiple-value-bind (sense terms constant quadratic) (problem-objective-terms problem)
    (declare (ignore constant))
    (let ((sigma (if (eq sense :maximize) -1 1))
          (linear (make-array n :initial-element 0))
          (hessian (and quadratic (make-array n))))
      (loop for (name . coefficient) in terms
            do (incf (svref linear (gethash name index)) (* sigma coefficient)))
      (when hessian
        (dotimes (i n)
          (setf (svref hessian i) (make-array n :initial-element 0)))
        ;; both halves: a square counts twice, a product once on each side
        (loop for ((x . y) . coefficient) in quadratic
              for i = (gethash x index)
              for j = (gethash y index)
              do (incf (svref (svref hessian i) j) (* sigma coefficient))
                 (incf (svref (svref hessian j) i) (* sigma coefficient))))
      (values sigma linear hessian))))

;;; Phase 1

(defun feasible-point (normals bounds fixed n take-step)
  "A point of the rows NORMALS_i . x >= BOUNDS_i (= where FIXED_i), found by
MINIMISE on the elastic problem. Two values: the point and NIL; or NIL and a
vector l by row with sum of l_i NORMALS_i = 0 and sum of l_i BOUNDS_i > 0,
l_i >= 0 on the inequalities. The origin, when it will do, costs no step."
  (let ((elastic '()) (levels '()) (owners '()))
    (flet ((add (normal bound owner)
             (let ((row (make-array (1+ n) :initial-element 1)))
               (replace row normal)
               (push row elastic)
               (push bound levels)
               (push owner owners))))
      (dotimes (i (length normals))
        (let ((normal (svref normals i))
              (bound (svref bounds i)))
          (add normal bound (cons i 1))
          (when (svref fixed i)
            (add (map 'simple-vector #'- normal) (- bound) (cons i -1))))))
    (let ((violation (reduce #'max levels :initial-value 0)))
      (if (zerop violation)
          (values (make-array n :initial-element 0) nil)
          (let ((start (make-array (1+ n) :initial-element 0))
                (linear (make-array (1+ n) :initial-element 0))
                (ground (make-array (1+ n) :initial-element 0)))
            (setf (svref start n) violation
                  (svref linear n) 1
                  (svref ground n) 1)
            ;; t >= 0 is the last row
            (push ground elastic)
            (push 0 levels)
            (push nil owners)
            (let ((owners (coerce (nreverse owners) 'simple-vector))
                  (rows (coerce (nreverse elastic) 'simple-vector)))
              (multiple-value-bind (status point working multipliers)
                  (minimise nil linear rows (coerce (nreverse levels) 'simple-vector)
                            (make-array (length rows) :initial-element nil)
                            start '() take-step)
                (unless (eq status :optimal)
                  (error "optimize-backend-qp: the elastic problem has no minimum."))
                (if (zerop (svref point n))
                    (values (subseq point 0 n) nil)
                    (let ((certificate (make-array (length normals) :initial-element 0)))
                      (loop for row in working
                            for multiplier in multipliers
                            for owner = (svref owners row)
                            when owner
                              do (incf (svref certificate (car owner))
                                       (* (cdr owner) multiplier)))
                      (values nil certificate))))))))))

;;; The backend

(defmethod backend-solve ((backend qp-backend) problem &key budget)
  "Solve PROBLEM by the active-set method. One budget step per pass of the
loop, in either phase, the pass that proves the answer included, and one for
an answer found without a pass; when BUDGET runs out and no handler of
OPTIMIZE-BUDGET-EXCEEDED allows more steps, the answer is a :BUDGET solution."
  (check-type budget (or null (integer 0)))
  (let* ((names (map 'simple-vector #'variable-name (problem-variables problem)))
         (n (length names))
         (index (variable-index names))
         (left budget)
         (iterations 0)
         (phase-1 nil))
    (declare (type (integer 0) iterations))
    (unwind-protect
         (block solving
           (flet ((take-step ()
                    ;; The budget is a gate in front of the pass: it never
                    ;; changes what the pass does.
                    (when (eql left 0)
                      (let ((more (signal-budget-exceeded budget)))
                        (if more
                            (setf left more)
                            (return-from solving (make-solution problem :budget)))))
                    (when left
                      (decf left))
                    (incf iterations))
                  (alist (vector)
                    (loop for name across names
                          for value across vector
                          collect (cons name value))))
             (multiple-value-bind (ids signs normals bounds fixed contradiction)
                 (problem-row-matrices problem index n)
               (when contradiction
                 (take-step)
                 (return-from solving
                   (make-solution problem :infeasible :multipliers (list contradiction))))
               (multiple-value-bind (start certificate)
                   (feasible-point normals bounds fixed n #'take-step)
                 (setf phase-1 iterations)
                 (unless start
                   (return-from solving
                     (make-solution problem :infeasible
                                    :multipliers
                                    (loop for id across ids
                                          for sign across signs
                                          for multiplier across certificate
                                          collect (cons id (- (* sign multiplier)))))))
                 (multiple-value-bind (sigma linear hessian)
                     (problem-objective-matrices problem index n)
                   (let* ((equalities (loop for i below (length fixed)
                                            when (svref fixed i) collect i))
                          (working (mapcar (lambda (position) (nth position equalities))
                                           (independent-subset
                                            (mapcar (lambda (i) (svref normals i)) equalities)
                                            n))))
                     (multiple-value-bind (status point a b)
                         (minimise hessian linear normals bounds fixed start working #'take-step)
                       (ecase status
                         (:optimal
                          (make-solution problem :optimal
                                         :values (alist point)
                                         :duals
                                         (loop for row in a
                                               for multiplier in b
                                               collect (cons (svref ids row)
                                                             (* sigma (svref signs row)
                                                                multiplier)))))
                         (:unbounded
                          (make-solution problem :unbounded
                                         :values (alist point)
                                         :ray (alist a)))))))))))
      ;; also when a handler leaves the solve
      (let ((phase-1 (or phase-1 iterations)))
        (setf (backend-statistics backend)
              (list :iterations iterations
                    :phase-1 phase-1
                    :phase-2 (- iterations phase-1)))))))

;;; Loading the system makes this backend the default when there is none.

(unless *optimize-backend*
  (setf *optimize-backend* (make-instance 'qp-backend)))
