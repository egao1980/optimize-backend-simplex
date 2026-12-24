(defsystem "optimize-backend-simplex"
  :version "0.1.1"
  :description "optimize-protocol backend: exact rational simplex for linear problems, pure Lisp"
  :author "Nikolai Matiushev"
  :license "MIT"
  :depends-on ((:version "optimize-protocol" "0.2.0"))
  :serial t
  :pathname "src"
  :components ((:file "package")
               (:file "simplex"))
  :in-order-to ((test-op (test-op "optimize-backend-simplex/tests"))))

(defsystem "optimize-backend-simplex/tests"
  :version "0.1.1"
  :description "Tests of optimize-backend-simplex, and the optimize-protocol conformance suite on it"
  :author "Nikolai Matiushev"
  :license "MIT"
  :depends-on ("optimize-backend-simplex"
               "optimize-protocol/conformance"
               (:version "rove" "0.11.1"))
  :serial t
  :pathname "tests"
  :components ((:file "package")
               (:file "problems")
               (:file "simplex"))
  :perform (test-op (o c)
                    (unless (symbol-call :optimize-backend-simplex/tests
                                         :run-with-simplex)
                      (error "tests failed for ~A" (component-name c)))))
