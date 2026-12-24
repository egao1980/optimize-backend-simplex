(in-package #:optimize-backend-simplex/tests)

;;; Fixtures: the backend under test, the classic cycling examples, and
;;; generated problems too large for the reference backend whose status is
;;; known by construction.

(defvar *backend-class* 'simplex-backend
  "The class of the backend the tests run on.")

(defun new-backend ()
  (make-instance *backend-class*))

(defun reference ()
  (make-instance 'reference-backend))

;;; Checks that need no backend

(defun feasible-point-p (problem values)
  "True when VALUES, an alist over every variable, satisfies every row."
  (every (lambda (row)
           (destructuring-bind (id relation terms right-hand-side) row
             (declare (ignore id))
             (funcall relation
                      (loop for (name . coefficient) in terms
                            sum (* coefficient (cdr (assoc name values))))
                      right-hand-side)))
         (problem-rows problem)))

(defun every-variable-boxed-p (problem)
  (every (lambda (variable) (and (variable-lower variable) (variable-upper variable)))
         (problem-variables problem)))

;;; The classic cycling examples: degenerate at the origin, where the
;;; textbook pivoting rule (largest coefficient, lowest index on ties) goes
;;; round for ever.

(defun beale-problem ()
  "Beale's example (1955). Minimise -3/4 x1 + 150 x2 - 1/50 x3 + 6 x4 on
  r1: 1/4 x1 - 60 x2 - 1/25 x3 + 9 x4 <= 0
  r2: 1/2 x1 - 90 x2 - 1/50 x3 + 3 x4 <= 0
  r3: x3 <= 1,  x >= 0.
The optimum is -1/20 at (1/25 0 1 0). There r2, r3 and the bounds of x2 and
x4 are tight and r1 is not (1/100 - 4/100 < 0): four independent tight rows
in four dimensions, so the point and the duals are unique. The duals
-3/2 on r2, -1/20 on r3, 15 on (:lower x2), 21/2 on (:lower x4) add up to
the objective: -3/2 (1/2 -90 -1/50 3) - 1/20 (0 0 1 0) + 15 (0 1 0 0) +
21/2 (0 0 0 1) = (-3/4 150 -1/50 6)."
  (make-problem
   :variables '((x1 :lower 0) (x2 :lower 0) (x3 :lower 0) (x4 :lower 0))
   :constraints '((:constraint r1 (<= (+ (* 1/4 x1) (* -60 x2) (* -1/25 x3) (* 9 x4)) 0))
                  (:constraint r2 (<= (+ (* 1/2 x1) (* -90 x2) (* -1/50 x3) (* 3 x4)) 0))
                  (:constraint r3 (<= x3 1)))
   :objective '(:minimize (+ (* -3/4 x1) (* 150 x2) (* -1/50 x3) (* 6 x4)))))

(defun chvatal-problem ()
  "Chvatal's example (Linear Programming, 1983, chapter 3). Maximise
10 x1 - 57 x2 - 9 x3 - 24 x4 on
  r1: 1/2 x1 - 11/2 x2 - 5/2 x3 + 9 x4 <= 0
  r2: 1/2 x1 - 3/2 x2 - 1/2 x3 + x4 <= 0
  r3: x1 <= 1,  x >= 0.
The optimum is 1 at (1 0 1 0), where r2, r3 and the bounds of x2 and x4 are
tight and r1 is not (1/2 - 5/2 < 0). The duals 18 on r2, 1 on r3, -30 on
(:lower x2), -42 on (:lower x4): 18 (1/2 -3/2 -1/2 1) + (1 0 0 0) -
30 (0 1 0 0) - 42 (0 0 0 1) = (10 -57 -9 -24)."
  (make-problem
   :variables '((x1 :lower 0) (x2 :lower 0) (x3 :lower 0) (x4 :lower 0))
   :constraints '((:constraint r1 (<= (+ (* 1/2 x1) (* -11/2 x2) (* -5/2 x3) (* 9 x4)) 0))
                  (:constraint r2 (<= (+ (* 1/2 x1) (* -3/2 x2) (* -1/2 x3) x4) 0))
                  (:constraint r3 (<= x1 1)))
   :objective '(:maximize (+ (* 10 x1) (* -57 x2) (* -9 x3) (* -24 x4)))))

;;; Constructed problems. A linear congruential generator of our own, as in
;;; the conformance suite: a seed names the same problem everywhere.

(defun make-generator (seed)
  "A function of one argument N: the next pseudo-random integer in [0, N)."
  (let ((state (mod (* (+ seed 1) 2654435761) 2147483648)))
    (flet ((next ()
             (setf state (mod (+ (* state 1103515245) 12345) 2147483648))
             (ash state -16)))
      (dotimes (i 4) (next))
      (lambda (n) (mod (next) n)))))

(defun numbered-symbol (prefix index)
  (intern (format nil "~A~D" prefix index) '#:optimize-backend-simplex/tests))

(defun sum-form (coefficients names)
  (cons '+ (loop for coefficient in coefficients
                 for name in names
                 unless (zerop coefficient)
                   collect (list '* coefficient name))))

(defun inner-product (coefficients numbers)
  (reduce #'+ (mapcar #'* coefficients numbers)))

(defun constructed-problem (kind seed variables constraints)
  "A problem of VARIABLES variables V0, V1, ... and CONSTRAINTS rows K0, K1,
... whose status is KIND by construction, and as second value a witness.

Every row holds at a chosen integer point, with slack on most inequalities.

:OPTIMAL     every variable is boxed around the point: the region is not
             empty and bounded. The witness is the point, an alist.
:INFEASIBLE  two more rows, CLASH-LOW: g . v >= k and CLASH-HIGH:
             2 g . v <= 2 k - 1, contradict each other. The witness is the
             certificate: -2 on CLASH-LOW, 1 on CLASH-HIGH reads 0 <= -1.
:UNBOUNDED   a direction is chosen first; each row gets the relation that
             the direction keeps, a variable is bounded only on the side
             the direction moves away from, and the objective improves
             along it. The witness is the certificate: the point and the
             direction."
  (let* ((next (make-generator seed))
         (names (loop for i below variables collect (numbered-symbol "V" i))))
    (flet ((pick (n) (funcall next n)))
      (let* ((point (loop repeat variables collect (- (pick 11) 5)))
             (direction (when (eq kind :unbounded)
                          (let ((d (loop repeat variables collect (- (pick 5) 2))))
                            (if (every #'zerop d) (cons 1 (rest d)) d))))
             (rows
               (loop for i below constraints
                     collect (let* ((coefficients (loop repeat variables
                                                        collect (if (zerop (pick 3))
                                                                    (- (pick 9) 4)
                                                                    0)))
                                    (at-point (inner-product coefficients point))
                                    (along (if direction
                                               (inner-product coefficients direction)
                                               0))
                                    (shape (pick 20))
                                    (relation (cond ((minusp along) '<=)
                                                    ((plusp along) '>=)
                                                    ((< shape 10) '<=)
                                                    ((< shape 17) '>=)
                                                    (t '=)))
                                    (slack (pick 7)))
                               (list :constraint (numbered-symbol "K" i)
                                     (list relation
                                           (sum-form coefficients names)
                                           (ecase relation
                                             (<= (+ at-point slack))
                                             (>= (- at-point slack))
                                             (= at-point)))))))
             (objective-coefficients (loop repeat variables collect (- (pick 11) 5)))
             (minimize-p (zerop (pick 2))))
        (ecase kind
          (:optimal
           (values
            (make-problem
             :variables (loop for name in names
                              for at in point
                              collect (list name :lower (- at 1 (pick 8))
                                                 :upper (+ at 1 (pick 8))))
             :constraints rows
             :objective (list (if minimize-p :minimize :maximize)
                              (sum-form objective-coefficients names)))
            (mapcar #'cons names point)))
          (:infeasible
           (let* ((g (let ((g (loop repeat variables collect (- (pick 7) 3))))
                       (if (every #'zerop g) (cons 1 (rest g)) g)))
                  (k (pick 9)))
             (values
              (make-problem
               :variables (loop for name in names
                                for at in point
                                collect (case (pick 3)
                                          (0 name)
                                          (1 (list name :lower (- at (pick 8))))
                                          (t (list name :lower (- at 1 (pick 8))
                                                        :upper (+ at 1 (pick 8))))))
               :constraints (append
                             rows
                             (list (list :constraint 'clash-low
                                         (list '>= (sum-form g names) k))
                                   (list :constraint 'clash-high
                                         (list '<=
                                               (sum-form (mapcar (lambda (c) (* 2 c)) g) names)
                                               (- (* 2 k) 1)))))
               :objective (list (if minimize-p :minimize :maximize)
                                (sum-form objective-coefficients names)))
              (list :infeasible :multipliers '((clash-low . -2) (clash-high . 1))))))
          (:unbounded
           (let* ((gain (inner-product objective-coefficients direction))
                  ;; an objective the direction changes
                  (coefficients (if (zerop gain) direction objective-coefficients))
                  (gain (inner-product coefficients direction)))
             (values
              (make-problem
               :variables (loop for name in names
                                for at in point
                                for d in direction
                                collect (let ((bound-p (zerop (pick 2))))
                                          (cond ((not bound-p) name)
                                                ((plusp d) (list name :lower (- at (pick 4))))
                                                ((minusp d) (list name :upper (+ at (pick 4))))
                                                (t (list name :lower (- at 1 (pick 4))
                                                              :upper (+ at 1 (pick 4)))))))
               :constraints rows
               :objective (list (if (plusp gain) :maximize :minimize)
                                (sum-form coefficients names)))
              (list :unbounded
                    :values (mapcar #'cons names point)
                    :ray (mapcar #'cons names direction))))))))))
