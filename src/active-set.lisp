(in-package #:optimize-backend-qp)

;;; The primal active-set loop: minimise c . x + 1/2 x . H x, H positive
;;; semidefinite (or absent: zero), on rows a_i . x >= b_i, some of them
;;; equalities, from a point that satisfies them.
;;;
;;; The working set W is a list of rows that are tight at x and have linearly
;;; independent normals. With g = c + H x and Z a basis of the directions
;;; that keep the rows of W tight, each pass is one of three cases:
;;;
;;;   Z'g = 0             stationary: g = sum of l_i a_i over W. An inequality
;;;                       with l_i < 0 leaves W; when there is none, x is
;;;                       optimal and the l_i are the multipliers.
;;;   Z'HZ u = -Z'g       a Newton direction d = Z u: x + d minimises on the
;;;                       rows of W, so the longest step is 1.
;;;   no such u           a ray: d = Z v with H d = 0 and g . d < 0. Nothing
;;;                       bounds the step but a row.
;;;
;;; A row outside W with a_i . d < 0 blocks the step at its ratio
;;; (a_i . x - b_i) / -(a_i . d); the row of the smallest ratio joins W when
;;; that is below the longest step. A ray that no row blocks is the answer
;;; :UNBOUNDED.
;;;
;;; Termination. Both choices are by least index: the row that enters among
;;; those of the smallest ratio, the inequality that leaves among those with a
;;; negative multiplier. A step of positive length lowers the objective, and
;;; at a row's leaving the objective is the minimum on the rows of W, a
;;; function of W alone: so from some pass on every step would have length
;;; zero, x and g fixed. Such passes cannot cycle (Bland): for the largest row
;;; t that both leaves and enters, g . d' is a sum of l_j (a_j . d') over rows
;;; that are in W where t leaves and outside it where t enters; every term is
;;; >= 0 by the two rules and the one of t is > 0, while g . d' < 0. Only
;;; "g is fixed" and "d' keeps W tight" are used, so a singular or zero H and
;;; a W of fewer rows than variables are covered.

(defun gradient (hessian linear x)
  "LINEAR + HESSIAN X; HESSIAN is NIL for zero."
  (if hessian
      (let ((gradient (copy-seq linear)))
        (dotimes (i (length gradient) gradient)
          (incf (svref gradient i) (dot (svref hessian i) x))))
      linear))

(defun direction (hessian gradient normals)
  "What the pass does at a point with GRADIENT and the working rows NORMALS
(a list of vectors). Three values: :STATIONARY, NIL and the multipliers of
the working rows, a list; or :NEWTON or :RAY and the direction."
  (let* ((n (length gradient))
         (basis (null-space normals n))
         (reduced (map 'simple-vector (lambda (z) (dot z gradient)) basis)))
    (cond ((every #'zerop reduced)
           (values :stationary nil (combination normals gradient)))
          ((null hessian)
           ;; nothing has curvature: the first basis vector with a slope
           (let* ((i (position-if-not #'zerop reduced))
                  (slope (svref reduced i)))
             (values :ray (along (make-array n :initial-element 0)
                                 (- (signum slope)) (nth i basis)))))
          (t
           (let* ((images (mapcar (lambda (z)
                                    (map 'simple-vector (lambda (row) (dot row z)) hessian))
                                  basis))
                  (matrix (map 'simple-vector
                               (lambda (z)
                                 (map 'simple-vector (lambda (image) (dot z image)) images))
                               basis)))
             (multiple-value-bind (u newton)
                 (solve-symmetric matrix (map 'simple-vector #'- reduced))
               (let ((d (combine basis u n)))
                 (cond (newton (values :newton d))
                       ((plusp (dot gradient d))
                        (values :ray (map 'simple-vector #'- d)))
                       (t (values :ray d))))))))))

(defun blocking-row (normals bounds inside x d)
  "The first row to block a step from X along D. Two values: the smallest
ratio and the row of least index that has it; NIL when no row blocks. INSIDE
is a bit vector: 1 for the rows of the working set, which D keeps."
  (let ((smallest nil)
        (blocking nil))
    (dotimes (i (length normals) (values smallest blocking))
      (when (zerop (sbit inside i))
        (let* ((normal (svref normals i))
               (rate (dot normal d)))
          (when (minusp rate)
            (let ((ratio (/ (- (dot normal x) (svref bounds i)) (- rate))))
              (when (or (null smallest) (< ratio smallest))
                (setf smallest ratio
                      blocking i)))))))))

(defun minimise (hessian linear normals bounds fixed start working take-step)
  "Minimise LINEAR . x + 1/2 x . HESSIAN x (HESSIAN: NIL for zero) on the
rows NORMALS_i . x >= BOUNDS_i, from START, which satisfies them, with the
working set WORKING, a list of indices of rows tight at START with
independent normals. FIXED_i is true for an equality: all the independent
ones are in WORKING and they never leave. TAKE-STEP is called before every
pass: it is the budget. Values: :OPTIMAL, the point, the working set and the
multipliers of its rows; or :UNBOUNDED, the point and the ray."
  (declare (type simple-vector normals bounds fixed start linear)
           (type list working)
           (type function take-step))
  (let ((x start)
        (inside (make-array (length normals) :element-type 'bit :initial-element 0)))
    (dolist (i working)
      (setf (sbit inside i) 1))
    (loop
      (funcall take-step)
      (multiple-value-bind (kind d multipliers)
          (direction hessian (gradient hessian linear x)
                     (mapcar (lambda (i) (svref normals i)) working))
        (if (eq kind :stationary)
            (let ((leaving nil))
              (loop for i in working
                    for multiplier in multipliers
                    when (and (minusp multiplier)
                              (not (svref fixed i))
                              (or (null leaving) (< i leaving)))
                      do (setf leaving i))
              (cond (leaving
                     (setf working (remove leaving working)
                           (sbit inside leaving) 0))
                    (t
                     (return (values :optimal x working multipliers)))))
            (multiple-value-bind (ratio blocking) (blocking-row normals bounds inside x d)
              (cond ((and (eq kind :newton) (or (null ratio) (>= ratio 1)))
                     (setf x (along x 1 d)))
                    ((null ratio)
                     (return (values :unbounded x d)))
                    (t
                     (setf x (along x ratio d)
                           working (append working (list blocking))
                           (sbit inside blocking) 1)))))))))
