(defpackage #:optimize-backend-qp/tests
  (:use #:cl #:rove #:optimize-protocol #:optimize-backend-qp)
  (:import-from #:optimize-protocol/conformance
                #:run-conformance
                #:reference-backend
                #:random-problem
                #:random-quadratic-problem
                #:random-squared-problem)
  (:import-from #:optimize-backend-simplex
                #:simplex-backend)
  (:export #:run-with-qp))
