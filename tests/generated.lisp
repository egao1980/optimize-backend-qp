(in-package #:optimize-backend-qp/tests)

;;; optimize-backend-qp: generated problems. Small ones are compared with
;;; the reference backend, linear ones with the simplex backend; larger
;;; ones, beyond the reference's reach, are known by construction or only
;;; have their certificate checked, which for a convex problem proves the
;;; answer.

;;; The reference backend as oracle

(defun expect-agreement (problem oracle)
  "The backend's answer to PROBLEM has the status and the objective of
ORACLE's, and is certified."
  (let ((solution (answer problem))
        (expected (solve problem :backend oracle)))
    (ok (eq (solution-status solution) (solution-status expected)))
    (ok (eql (solution-objective solution) (solution-objective expected)))
    (expect-certified problem solution)))

(deftest-parametrize generated-quadratic-problems-equal-the-reference
    ((seed) :rows (loop for seed from 9000 below 9060 collect (list seed)))
  (expect-agreement (random-quadratic-problem seed) (reference)))

(deftest-parametrize generated-one-variable-quadratic-problems-equal-the-reference
    ((seed) :rows (loop for seed from 9100 below 9120 collect (list seed)))
  (expect-agreement (random-quadratic-problem seed :variables 1 :constraints 2 :squares 1)
                    (reference)))

(deftest-parametrize generated-wider-quadratic-problems-equal-the-reference
    ((seed) :rows (loop for seed from 9200 below 9240 collect (list seed)))
  (expect-agreement (random-quadratic-problem seed :variables 3 :constraints 3 :squares 3)
                    (reference)))

(deftest-parametrize generated-four-variable-quadratic-problems-equal-the-reference
    ((seed) :rows (loop for seed from 9300 below 9316 collect (list seed)))
  (expect-agreement (random-quadratic-problem seed :variables 4 :constraints 4 :squares 3)
                    (reference)))

(deftest-parametrize generated-five-variable-quadratic-problems-equal-the-reference
    ((seed) :rows (loop for seed from 9400 below 9406 collect (list seed)))
  (expect-agreement (random-quadratic-problem seed :variables 5 :constraints 5 :squares 4)
                    (reference)))

(deftest-parametrize generated-linear-problems-equal-the-reference
    ((seed) :rows (loop for seed from 9500 below 9530 collect (list seed)))
  (expect-agreement (random-problem seed :variables 3 :constraints 4) (reference)))

(deftest-parametrize constructed-problems-equal-the-reference
    ((kind seed) :rows (loop for kind in '(:optimal :infeasible :unbounded)
                             append (loop for seed from 1 to 6 collect (list kind seed))))
  ;; the constructed family at a size the reference reaches: the fixture is
  ;; what it says, and both backends say so
  (let ((solution (expect-constructed kind seed 3 3 :squares 2)))
    (ok (eql (solution-objective solution)
             (solution-objective (solve (solution-problem solution) :backend (reference)))))))

;;; Squared levels, through the protocol's stages on both sides

(defun squared-violations (problem violations)
  "The entries of VIOLATIONS, ((id . amount) ...), for the soft rows of the
squared levels of PROBLEM: the ones every optimal point agrees on."
  (let ((kinds (problem-violation problem)))
    (loop for (id nil nil nil level) in (problem-soft-rows problem)
          for entry = (assoc id violations :test #'equal)
          when (and entry (eq (cdr (assoc level kinds)) :squared))
            collect entry)))

(defun expect-agreement-with-levels (problem)
  "The backend's answer to PROBLEM, which has soft rows, agrees with the
reference's: the status; for :OPTIMAL the total of every level, the
objectives, the violation of every row of a squared level, at a point
that satisfies the required rows; for :INFEASIBLE a Farkas certificate."
  (let* ((solution (answer problem))
         (expected (solve problem :backend (reference)))
         (status (solution-status solution)))
    (ok (eq status (solution-status expected)))
    (ok (eq (solution-problem solution) problem))
    (ok (solution-exact-p solution))
    (case status
      (:optimal
       (let ((values (solution-values solution)))
         (ok (equal (mapcar #'car values) (names-of problem)))
         (ok (eq t (problem-satisfied-p problem values)))
         (ok (equal (problem-violation-totals problem values)
                    (problem-violation-totals problem (solution-values expected))))
         (ok (equal (solution-objective solution) (solution-objective expected)))
         (ok (equal (solution-objective solution) (objective-at problem values)))
         (ok (equal (squared-violations problem (solution-violations solution))
                    (squared-violations problem (solution-violations expected))))))
      (:infeasible
       (ok (eq t (check-certificate problem (solution-certificate solution))))))))

(deftest-parametrize generated-problems-with-squared-levels-equal-the-reference
    ((seed) :rows (loop for seed from 9600 below 9630 collect (list seed)))
  (expect-agreement-with-levels (random-squared-problem seed)))

(deftest-parametrize generated-wider-problems-with-squared-levels-equal-the-reference
    ((seed) :rows (loop for seed from 9700 below 9706 collect (list seed)))
  (expect-agreement-with-levels (random-squared-problem seed :variables 3 :constraints 2 :soft 3)))

;;; Linear problems: the simplex backend as oracle, at any size

(deftest-parametrize generated-linear-problems-equal-simplex
    ((seed) :rows (loop for seed from 9800 below 9830 collect (list seed)))
  (expect-agreement (random-problem seed :variables 4 :constraints 5) (simplex)))

(deftest-parametrize larger-linear-problems-equal-simplex-8x10
    ((seed) :rows (loop for seed from 9900 below 9916 collect (list seed)))
  (expect-agreement (random-problem seed :variables 8 :constraints 10) (simplex)))

(deftest-parametrize larger-linear-problems-equal-simplex-12x16
    ((seed) :rows (loop for seed from 10000 below 10008 collect (list seed)))
  (expect-agreement (random-problem seed :variables 12 :constraints 16) (simplex)))

(deftest-parametrize constructed-linear-problems-equal-simplex
    ((kind seed variables constraints)
     :rows (loop for kind in '(:optimal :infeasible :unbounded)
                 append (loop for (seed variables constraints)
                                in '((1 12 16) (2 12 16) (3 16 24) (4 20 30))
                              collect (list kind seed variables constraints))))
  (let ((solution (expect-constructed kind seed variables constraints :squares 0)))
    (ok (equal (problem-requirements (solution-problem solution)) '(:linear)))
    (ok (eql (solution-objective solution)
             (solution-objective (solve (solution-problem solution) :backend (simplex)))))))

;;; Beyond the reference's reach: the status is known by construction

(deftest-parametrize larger-problems-12x16
    ((kind seed) :rows (loop for kind in '(:optimal :infeasible :unbounded)
                             append (loop for seed from 1 to 5 collect (list kind seed))))
  (expect-constructed kind seed 12 16 :squares 6))

(deftest-parametrize larger-problems-16x24
    ((kind seed) :rows (loop for kind in '(:optimal :infeasible :unbounded)
                             append (loop for seed from 11 to 13 collect (list kind seed))))
  (expect-constructed kind seed 16 24 :squares 8))

(deftest-parametrize larger-problems-20x30
    ((kind seed) :rows (loop for kind in '(:optimal :infeasible :unbounded)
                             append (loop for seed from 21 to 22 collect (list kind seed))))
  (expect-constructed kind seed 20 30 :squares 10))

;;; and whatever the status, the certificate must stand

(deftest-parametrize larger-generated-problems-are-certified-8x10
    ((seed) :rows (loop for seed from 11000 below 11012 collect (list seed)))
  (let ((problem (random-quadratic-problem seed :variables 8 :constraints 10 :squares 4)))
    (expect-certified problem (answer problem))))

(deftest-parametrize larger-generated-problems-are-certified-12x12
    ((seed) :rows (loop for seed from 12000 below 12008 collect (list seed)))
  (let ((problem (random-quadratic-problem seed :variables 12 :constraints 12 :squares 6)))
    (expect-certified problem (answer problem))))
