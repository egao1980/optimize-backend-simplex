(in-package #:optimize-backend-simplex/tests)

;;; optimize-backend-simplex: the protocol's conformance suite on a
;;; SIMPLEX-BACKEND (RUN-WITH-SIMPLEX), and the tests of this file.

(defun run-with-simplex ()
  "Run the tests of this package, then the optimize-protocol conformance
suite on a SIMPLEX-BACKEND. True only when both passed. The test-op of
optimize-backend-simplex/tests calls this."
  (let ((own (rove:run-suite '#:optimize-backend-simplex/tests))
        (conformance (run-conformance (make-instance 'simplex-backend))))
    (and own conformance t)))

(defun expect-certified (problem solution)
  "SOLUTION has one of the three statuses and carries a certificate of it
that CHECK-CERTIFICATE accepts."
  (let ((status (solution-status solution))
        (certificate (solution-certificate solution)))
    (ok (member status '(:optimal :infeasible :unbounded)))
    (ok (and (consp certificate) (eq (first certificate) status)))
    (ok (eq t (check-certificate problem certificate)))
    (ok (solution-exact-p solution))
    (when (eq status :optimal)
      (ok (feasible-point-p problem (solution-values solution)))
      (ok (every #'rationalp (mapcar #'cdr (solution-values solution))))
      (ok (equal (getf (rest certificate) :duals) (solution-duals solution))))))

;;; Capabilities and the load-time default

(deftest capabilities
  (ok (equal (backend-capabilities (make-instance 'simplex-backend))
             '(:linear :integer :exact :duals :certificate :bounds))))

(deftest loading-sets-the-default-backend
  ;; *OPTIMIZE-BACKEND* was NIL when the system was loaded
  (ok (typep *optimize-backend* 'simplex-backend))
  (ok (eq (default-backend) *optimize-backend*))
  ;; so SOLVE needs no :backend: maximise x on x <= 4
  (let ((solution (solve (make-problem :variables '(x)
                                       :constraints '((<= x 4))
                                       :objective '(:maximize x)))))
    (ok (eq (solution-status solution) :optimal))
    (ok (eql (solution-objective solution) 4))))

;;; Cycling examples

(deftest beale-s-example-terminates
  (let* ((problem (beale-problem))
         (solution (solve problem :backend (new-backend))))
    (ok (eq (solution-status solution) :optimal))
    (ok (eql (solution-objective solution) -1/20))
    (ok (equal (solution-values solution) '((x1 . 1/25) (x2 . 0) (x3 . 1) (x4 . 0))))
    (ok (equal (solution-duals solution)
               '((r2 . -3/2) (r3 . -1/20) ((:lower x2) . 15) ((:lower x4) . 21/2))))
    (expect-certified problem solution)))

(deftest chvatal-s-example-terminates
  (let* ((problem (chvatal-problem))
         (solution (solve problem :backend (new-backend))))
    (ok (eq (solution-status solution) :optimal))
    (ok (eql (solution-objective solution) 1))
    (ok (equal (solution-values solution) '((x1 . 1) (x2 . 0) (x3 . 1) (x4 . 0))))
    (ok (equal (solution-duals solution)
               '((r2 . 18) (r3 . 1) ((:lower x2) . -30) ((:lower x4) . -42))))
    (expect-certified problem solution)))

(deftest degenerate-origin-with-nowhere-to-go
  ;; Beale's rows without r3: the region is a cone at the origin, a
  ;; degenerate vertex, and the objective falls along it for ever. The
  ;; direction (0 0 1 0) keeps r1 (-1/25) and r2 (-1/50) and lowers the
  ;; objective by 1/50 a unit.
  (let* ((problem (make-problem
                   :variables '((x1 :lower 0) (x2 :lower 0) (x3 :lower 0) (x4 :lower 0))
                   :constraints '((:constraint r1 (<= (+ (* 1/4 x1) (* -60 x2) (* -1/25 x3)
                                                         (* 9 x4))
                                                      0))
                                  (:constraint r2 (<= (+ (* 1/2 x1) (* -90 x2) (* -1/50 x3)
                                                         (* 3 x4))
                                                      0)))
                   :objective '(:minimize (+ (* -3/4 x1) (* 150 x2) (* -1/50 x3) (* 6 x4)))))
         (solution (solve problem :backend (new-backend))))
    (ok (eq t (check-certificate problem '(:unbounded
                                           :values ((x1 . 0) (x2 . 0) (x3 . 0) (x4 . 0))
                                           :ray ((x3 . 1))))))
    (ok (eq (solution-status solution) :unbounded))
    (expect-certified problem solution)))

;;; Exactness

(deftest optimum-of-one-third
  ;; maximise x + y on x + 2y <= 1, 2x + y <= 1: (1/3 1/3), 2/3, duals 1/3
  (let* ((problem (make-problem :variables '(x y)
                                :constraints '((:constraint p (<= (+ x (* 2 y)) 1))
                                               (:constraint q (<= (+ (* 2 x) y) 1)))
                                :objective '(:maximize (+ x y))))
         (solution (solve problem :backend (new-backend))))
    (ok (eq (solution-status solution) :optimal))
    (ok (eql (solution-objective solution) 2/3))
    (ok (equal (solution-values solution) '((x . 1/3) (y . 1/3))))
    (ok (equal (solution-duals solution) '((p . 1/3) (q . 1/3))))
    (expect-certified problem solution))
  ;; minimise x on 3x >= 1, 7x >= 2: the larger of 1/3 and 2/7
  (let* ((problem (make-problem :variables '(x)
                                :constraints '((>= (* 3 x) 1) (>= (* 7 x) 2))
                                :objective '(:minimize x)))
         (solution (solve problem :backend (new-backend))))
    (ok (eql (solution-objective solution) 1/3))
    (ok (eql (solution-value solution 'x) 1/3))
    (expect-certified problem solution)))

;;; The reference backend as oracle

(defun expect-reference-answer (problem)
  (let ((expected (solve problem :backend (reference)))
        (actual (solve problem :backend (new-backend))))
    (ok (eq (solution-status actual) (solution-status expected)))
    (ok (eql (solution-objective actual) (solution-objective expected)))
    (expect-certified problem actual)))

(deftest-parametrize generated-problems-equal-the-reference
    ((seed) :rows (loop for seed from 1000 below 1060 collect (list seed)))
  (expect-reference-answer (random-problem seed)))

(deftest-parametrize generated-wider-problems-equal-the-reference
    ((seed) :rows (loop for seed from 2000 below 2020 collect (list seed)))
  (expect-reference-answer (random-problem seed :variables 4 :constraints 4)))

(deftest-parametrize generated-five-variable-problems-equal-the-reference
    ((seed) :rows (loop for seed from 3000 below 3020 collect (list seed)))
  (expect-reference-answer (random-problem seed :variables 5 :constraints 3)))

;;; Beyond the reference's reach: the status is known by construction, and
;;; CHECK-CERTIFICATE is the judge of the answer.

(defun expect-constructed (kind seed variables constraints)
  (multiple-value-bind (problem witness) (constructed-problem kind seed variables constraints)
    ;; the fixture is what it says
    (ecase kind
      (:optimal (ok (and (feasible-point-p problem witness)
                         (every-variable-boxed-p problem))))
      ((:infeasible :unbounded) (ok (eq t (check-certificate problem witness)))))
    (let ((solution (solve problem :backend (new-backend))))
      (ok (eq (solution-status solution) kind))
      (expect-certified problem solution)
      (when (eq kind :optimal)
        ;; no worse than the point the problem was built around
        (multiple-value-bind (sense terms constant) (problem-objective-terms problem)
          (let ((at-witness (+ constant
                               (loop for (name . coefficient) in terms
                                     sum (* coefficient (cdr (assoc name witness)))))))
            (ok (if (eq sense :minimize)
                    (<= (solution-objective solution) at-witness)
                    (>= (solution-objective solution) at-witness)))))))))

(deftest-parametrize larger-problems-12x16
    ((kind seed)
     :rows (loop for kind in '(:optimal :infeasible :unbounded)
                 append (loop for seed from 1 to 6 collect (list kind seed))))
  (expect-constructed kind seed 12 16))

(deftest-parametrize larger-problems-20x24
    ((kind seed)
     :rows (loop for kind in '(:optimal :infeasible :unbounded)
                 append (loop for seed from 11 to 12 collect (list kind seed))))
  (expect-constructed kind seed 20 24))

(deftest-parametrize larger-problems-30x40
    ((kind seed)
     :rows '((:optimal 21) (:infeasible 22) (:unbounded 23)))
  (expect-constructed kind seed 30 40))

(deftest-parametrize larger-generated-problems-are-certified
    ((seed) :rows (loop for seed from 4000 below 4012 collect (list seed)))
  ;; whatever the status, the certificate must stand
  (let ((problem (random-problem seed :variables 12 :constraints 16)))
    (expect-certified problem (solve problem :backend (new-backend)))))

(deftest-parametrize larger-square-generated-problems-are-certified
    ((seed) :rows (loop for seed from 4000 below 4020 collect (list seed)))
  ;; fewer rows: more of these are feasible, and many unbounded
  (let ((problem (random-problem seed :variables 12 :constraints 12)))
    (expect-certified problem (solve problem :backend (new-backend)))))

;;; Statistics

(defun statistics-after (&rest problems)
  "The statistics of a fresh backend after solving PROBLEMS in order."
  (let ((backend (make-instance 'simplex-backend)))
    (dolist (problem problems)
      (solve problem :backend backend))
    (simplex-backend-statistics backend)))

(defun counter-p (x)
  (and (integerp x) (>= x 0)))

(deftest statistics-of-a-solve
  (dolist (problem (list (beale-problem)
                         (constructed-problem :optimal 1 12 16)
                         (constructed-problem :infeasible 1 12 16)
                         (constructed-problem :unbounded 1 12 16)
                         ;; nothing to do still takes an iteration
                         (make-problem :variables '(x))))
    (let ((statistics (statistics-after problem)))
      (ok (counter-p (getf statistics :iterations)))
      (ok (counter-p (getf statistics :pivots)))
      (ok (>= (getf statistics :iterations) 1))
      ;; a plist of exactly these two
      (ok (null (set-exclusive-or (loop for key in statistics by #'cddr collect key)
                                  '(:iterations :pivots)))))))

(deftest statistics-are-of-the-last-solve
  ;; a solve does not add to the one before it
  (ok (equal (statistics-after (constructed-problem :optimal 2 12 16) (chvatal-problem))
             (statistics-after (chvatal-problem))))
  (ok (equal (statistics-after (chvatal-problem) (constructed-problem :optimal 2 12 16))
             (statistics-after (constructed-problem :optimal 2 12 16)))))

;;; Budget: a step is a simplex iteration

(defun budget-run (problem budget allowance)
  "PROBLEM solved on a fresh backend under BUDGET; each time it runs out
ALLOWANCE more steps are allowed, or none when ALLOWANCE is NIL. Three
values: the solution, the number of times the budget ran out, and the
backend."
  (let ((backend (make-instance 'simplex-backend))
        (ran-out 0))
    (values (handler-bind ((optimize-budget-exceeded
                             (lambda (condition)
                               (incf ran-out)
                               (when allowance
                                 (store-value allowance condition)))))
              (solve problem :backend backend :budget budget))
            ran-out
            backend)))

(deftest budget-zero-runs-out
  (dolist (problem (list (beale-problem) (make-problem :variables '(x))))
    (multiple-value-bind (solution ran-out) (budget-run problem 0 nil)
      (ok (eq (solution-status solution) :budget))
      (ok (null (solution-values solution)))
      (ok (null (solution-certificate solution)))
      (ok (= ran-out 1)))))

(deftest-parametrize budget-is-counted-in-iterations
    ((name) :rows '((beale) (chvatal) (optimal) (infeasible) (unbounded)))
  (let* ((problem (ecase name
                    (beale (beale-problem))
                    (chvatal (chvatal-problem))
                    (optimal (constructed-problem :optimal 3 12 16))
                    (infeasible (constructed-problem :infeasible 3 12 16))
                    (unbounded (constructed-problem :unbounded 3 12 16))))
         (iterations (getf (statistics-after problem) :iterations))
         (status (solution-status (solve problem :backend (make-instance 'simplex-backend)))))
    (ok (>= iterations 1))
    ;; a budget of exactly the iterations it needs is enough
    (multiple-value-bind (solution ran-out backend) (budget-run problem iterations nil)
      (ok (eq (solution-status solution) status))
      (ok (zerop ran-out))
      (ok (= (getf (simplex-backend-statistics backend) :iterations) iterations)))
    ;; one below runs out
    (multiple-value-bind (solution ran-out) (budget-run problem (1- iterations) nil)
      (ok (eq (solution-status solution) :budget))
      (ok (= ran-out 1)))
    ;; allowed one step at a time, it runs out once per iteration
    (multiple-value-bind (solution ran-out) (budget-run problem 0 1)
      (ok (eq (solution-status solution) status))
      (ok (= ran-out iterations)))
    ;; STORE-VALUE continues to the same answer
    (multiple-value-bind (solution ran-out) (budget-run problem (1- iterations) 1)
      (ok (eq (solution-status solution) status))
      (ok (= ran-out 1))
      (expect-certified problem solution))))
