(defpackage #:optimize-backend-simplex
  (:use #:cl #:optimize-protocol)
  (:export #:simplex-backend
           #:simplex-backend-statistics
           ;; 0.2.0: branch and bound
           #:simplex-backend-nodes
           #:simplex-backend-node-limit
           #:simplex-backend-time-limit))
