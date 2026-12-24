(defsystem "optimize-backend-qp"
  :version "0.1.0"
  :description "optimize-protocol backend: convex quadratic problems over exact rationals, pure Lisp"
  :author "Nikolai Matiushev"
  :license "MIT"
  :depends-on ((:version "optimize-protocol" "0.3.0"))
  :serial t
  :pathname "src"
  :components ((:file "package")))
