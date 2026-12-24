(defsystem "optimize-backend-qp"
  :version "0.1.0"
  :description "optimize-protocol backend: convex quadratic problems over exact rationals, pure Lisp"
  :author "Nikolai Matiushev"
  :license "MIT"
  :depends-on ((:version "optimize-protocol" "0.3.0"))
  :serial t
  :pathname "src"
  :components ((:file "package")
               (:file "linear-algebra")
               (:file "active-set")
               (:file "qp"))
  :in-order-to ((test-op (test-op "optimize-backend-qp/tests"))))

(defsystem "optimize-backend-qp/tests"
  :version "0.1.0"
  :description "Tests of optimize-backend-qp, and the optimize-protocol conformance suite on it"
  :author "Nikolai Matiushev"
  :license "MIT"
  :depends-on ("optimize-backend-qp"
               "optimize-protocol/conformance"
               "optimize-backend-simplex"
               (:version "rove" "0.15.1"))
  :serial t
  :pathname "tests"
  :components ((:file "package")
               (:file "support")
               (:file "problems")
               (:file "backend")
               (:file "solve")
               (:file "least-squares")
               (:file "generated"))
  :perform (test-op (o c)
                    (unless (symbol-call :optimize-backend-qp/tests
                                         :run-with-qp)
                      (error "tests failed for ~A" (component-name c)))))
