(in-package #:optimize-backend-qp)

;;; A stub, so that the test system loads: the class with no methods and the
;;; reader of the statistics with none. The implementation replaces this file.

(defclass qp-backend ()
  ()
  (:documentation "A backend of optimize-protocol for convex quadratic problems, in exact rational arithmetic."))

(defgeneric qp-backend-statistics (backend)
  (:documentation "A plist about the last solve on BACKEND; :ITERATIONS is the number of steps it took."))
