(defpackage #:optimize-backend-simplex/tests
  (:use #:cl #:rove #:optimize-protocol #:optimize-backend-simplex)
  (:import-from #:optimize-protocol/conformance
                #:reference-backend
                #:run-conformance
                #:random-problem
                #:random-integer-problem
                #:random-zero-one-problem)
  (:import-from #:optimize-protocol/acceptance
                #:judge
                #:judgement-accepted-p
                #:accept
                #:optimize-not-accepted
                #:extend-criteria
                #:*default-criteria*)
  (:export #:run-with-simplex))
