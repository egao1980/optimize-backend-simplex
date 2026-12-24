(in-package #:optimize-backend-simplex)

;;; Contract stubs for optimize-backend-simplex 0.1.0: the class, its
;;; capabilities and the load-time default are as specified; BACKEND-SOLVE
;;; and SIMPLEX-BACKEND-STATISTICS signal a plain ERROR. The implementation
;;; replaces them and may reorganise the files under src/. The contract is
;;; the "OP0 contract" section of cl-stack docs/capabilities/optimize.md.

(defclass simplex-backend ()
  ()
  (:documentation "Exact rational simplex for linear problems: no floats, no
tolerance. Terminates on degenerate problems; returns duals and a
certificate with every :OPTIMAL answer, Farkas multipliers with every
:INFEASIBLE one, a point and a ray with every :UNBOUNDED one. One budget
step per simplex iteration."))

(defmethod backend-capabilities ((backend simplex-backend))
  (list :linear :exact :duals :certificate))

(defmethod backend-solve ((backend simplex-backend) problem &key budget)
  (declare (ignore problem budget))
  (error "optimize-backend-simplex: ~S is not implemented" 'backend-solve))

(defun simplex-backend-statistics (backend)
  "The statistics of the last solve on BACKEND: (:iterations n :pivots n)."
  (declare (ignore backend))
  (error "optimize-backend-simplex: ~S is not implemented" 'simplex-backend-statistics))

;;; Loading the system makes the simplex the default backend, unless the
;;; caller or another backend system set one first.
(unless *optimize-backend*
  (setf *optimize-backend* (make-instance 'simplex-backend)))
