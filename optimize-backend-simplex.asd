(defsystem "optimize-backend-simplex"
  :version "0.3.0"
  :description "optimize-protocol backend: exact rational simplex for linear problems, branch and bound for integer variables, pure Lisp"
  :author "Nikolai Matiushev"
  :license "MIT"
  :depends-on ((:version "optimize-protocol" "0.6.0"))
  :serial t
  :pathname "src"
  :components ((:file "package")
               (:file "simplex"))
  :in-order-to ((test-op (test-op "optimize-backend-simplex/tests"))))

(defsystem "optimize-backend-simplex/tests"
  :version "0.3.0"
  :description "Tests of optimize-backend-simplex, and the optimize-protocol conformance suite on it"
  :author "Nikolai Matiushev"
  :license "MIT"
  :depends-on ("optimize-backend-simplex"
               (:version "optimize-protocol/conformance" "0.6.0")
               (:version "optimize-protocol/acceptance" "0.6.0")
               (:version "rove" "0.15.1")
               (:version "rove-fixtures" "0.1.2"))
  :serial t
  :pathname "tests"
  :components ((:file "package")
               (:file "problems")
               (:file "simplex")
               (:file "integer-problems")
               (:file "integer")
               (:file "search")
               (:file "limits")
               (:file "region")
               (:file "region-cost")
               (:file "region-budget"))
  :perform (test-op (o c)
                    (unless (symbol-call :optimize-backend-simplex/tests
                                         :run-with-simplex)
                      (error "tests failed for ~A" (component-name c)))))
