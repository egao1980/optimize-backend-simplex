(in-package #:optimize-backend-simplex/tests)

;;; 0.2.0: the search itself. It is deterministic; its node selection and
;;; branching rule are those of the contract, seen here through the number of
;;; relaxations solved (SIMPLEX-BACKEND-NODES) on problems small enough to
;;; trace by hand; and what the statistics say after a search.
;;;
;;; A node is one relaxation, solved when the search selects it. A node that
;;; waits has the bound of its parent's relaxation.

;;; Problems of the traces

(defun tenths-problem (tenths)
  "Maximise x, an integer in [0, 5], on cut: 10x <= TENTHS."
  (make-problem :variables '((x :kind :integer :lower 0 :upper 5))
                :constraints `((:constraint cut (<= (* 10 x) ,tenths)))
                :objective '(:maximize x)))

(defun wedge-problem (variables)
  "Maximise x + y over integers on cap: 2x <= 3 and under: y <= x - 1. The
relaxation is at (3/2, 1/2), 2, both halves; the optimum is (1, 0), 1.
VARIABLES gives the declaration order."
  (make-problem :variables (loop for name in variables collect (list name :kind :integer))
                :constraints '((:constraint cap (<= (* 2 x) 3))
                               (:constraint under (<= (- y x) -1)))
                :objective '(:maximize (+ x y))))

(defun slope-problem ()
  "Maximise x + y over integers, y declared first, on cap: 2x <= 3 and
slope: 5y <= 9x - 9. The relaxation is at x = 3/2, y = 9/10: 12/5. The
optimum is x = 1, y = 0: 1."
  (make-problem :variables '((y :kind :integer) (x :kind :integer))
                :constraints '((:constraint cap (<= (* 2 x) 3))
                               (:constraint slope (<= (* 5 y) (- (* 9 x) 9))))
                :objective '(:maximize (+ x y))))

(defun trace-problem (name)
  (ecase name
    (tenths-25 (tenths-problem 25))
    (tenths-23 (tenths-problem 23))
    (tenths-27 (tenths-problem 27))
    (wedge-x-first (wedge-problem '(x y)))
    (wedge-y-first (wedge-problem '(y x)))
    (slope (slope-problem))
    (triangle (cover-problem '((0 2) (0 1) (1 2)) '(1 1 1)))
    (thirds (thirds-problem '(:maximize n)))
    (thirds-unbounded (thirds-problem '(y :lower 0) '(:maximize y)))
    (four-items (four-item-knapsack))))

;;; Node counts

(deftest-parametrize nodes-of-hand-traced-searches
    ((name nodes status objective)
     :rows '(;; root 5/2; x <= 2 is an integer point; x >= 3 waits with 5/2
             ;; and is infeasible
             (tenths-25 3 :optimal 2)
             (tenths-23 3 :optimal 2)
             (tenths-27 3 :optimal 2)
             ;; Both fractional parts are 1/2: the first declared is branched.
             ;; x first: x <= 1 gives (1, 0); x >= 2 is infeasible.
             (wedge-x-first 3 :optimal 1)
             ;; y first: y <= 0 gives (3/2, 0), then x <= 1 gives (1, 0); the
             ;; two that wait, y >= 1 with 2 and x >= 2 with 3/2, are
             ;; infeasible.
             (wedge-y-first 5 :optimal 1)
             ;; x at 1/2 is nearer a half than y at 9/10, whatever the order
             ;; of declaration: x <= 1 gives (1, 0), x >= 2 is infeasible.
             ;; Branching y first would take five nodes.
             (slope 3 :optimal 1)
             ;; s0 <= 0 gives the cover {s1 s2}, 2; s0 >= 1 waits with 3/2
             ;; and its relaxation, 2, is not better
             (triangle 3 :optimal 2)
             ;; both children are infeasible
             (thirds 3 :infeasible nil)
             ;; the same search, over the rows with no objective
             (thirds-unbounded 3 :infeasible nil)
             ;; Six nodes down to the first incumbent, {b d}: 15 (the root;
             ;; c <= 0; d >= 1; b >= 1; a >= 1, infeasible; a <= 0), then
             ;; seven by best bound. The last seven were traced with a
             ;; prototype of the contract's rule, not by hand; the count is
             ;; the same whichever of two siblings counts as the older.
             (four-items 13 :optimal 21)))
  (multiple-value-bind (solution backend) (solve-fresh (trace-problem name))
    (ok (eq (solution-status solution) status))
    (ok (eql (solution-objective solution) objective))
    (ok (eql (simplex-backend-nodes backend) nodes))))

(deftest the-wedge-ends-where-the-trace-says
  (ok (equal (solution-values (solve-fresh (wedge-problem '(x y)))) '((x . 1) (y . 0))))
  (ok (equal (solution-values (solve-fresh (wedge-problem '(y x)))) '((y . 0) (x . 1))))
  (ok (equal (solution-values (solve-fresh (slope-problem))) '((y . 0) (x . 1)))))

;;; Determinism

(defun answer-record (solution backend)
  "Everything a caller can see of an answer and of the search behind it."
  (list (solution-status solution)
        (solution-values solution)
        (solution-objective solution)
        (solution-bound solution)
        (solution-duals solution)
        (solution-certificate solution)
        (simplex-backend-statistics backend)
        (simplex-backend-nodes backend)))

(defun record-of (problem &rest initargs)
  (multiple-value-call #'answer-record (apply #'solve-fresh problem initargs)))

(defun determinism-problem (name)
  (ecase name
    (four-items (four-item-knapsack))
    (triangle (cover-problem '((0 2) (0 1) (1 2)) '(1 1 1)))
    (knapsack-20 (seeded-knapsack 2 20))
    (within-a-load (assignment-problem (seeded-table 1 6 20) (seeded-table 101 6 9) 18))
    (thirds (thirds-problem '(:maximize n)))
    (strip (make-problem
            :variables '((x :kind :integer) (y :kind :integer))
            :constraints '((:constraint above (<= (- y x) 1/2))
                           (:constraint below (<= (- (* 2 x) (* 2 y)) 1))
                           (:constraint from (>= (* 2 x) 1)))
            :objective '(:maximize (+ x y))))
    (generated (random-integer-problem 3007 :variables 5 :constraints 4 :reals 2))))

(deftest-parametrize the-same-problem-gives-the-same-search
    ((name) :rows '((four-items) (triangle) (knapsack-20) (within-a-load) (thirds) (strip)
                    (generated)))
  (let* ((problem (determinism-problem name))
         (record (record-of problem)))
    ;; a fresh backend
    (ok (equal (record-of problem) record))
    ;; the same problem, built again from its form
    (ok (equal (record-of (read-problem (problem-form problem))) record))
    ;; the same backend, after another search
    (let ((backend (new-backend)))
      (solve (four-item-knapsack) :backend backend)
      (ok (equal (answer-record (solve problem :backend backend) backend) record)))))

(deftest the-same-stopped-search-gives-the-same-answer
  (let ((problem (seeded-knapsack 2 20)))
    (dolist (limit '(1 2 5 10 15))
      (ok (equal (record-of problem :node-limit limit)
                 (record-of problem :node-limit limit))))
    (dolist (budget '(10 100 1000))
      (flet ((run ()
               (let ((backend (new-backend)))
                 (answer-record (solve problem :backend backend :budget budget) backend))))
        (ok (equal (run) (run)))))))

;;; Statistics

(deftest statistics-of-a-search
  (dolist (name '(four-items triangle wedge-y-first thirds thirds-unbounded))
    (multiple-value-bind (solution backend) (solve-fresh (trace-problem name))
      (declare (ignore solution))
      (let ((statistics (simplex-backend-statistics backend))
            (nodes (simplex-backend-nodes backend)))
        ;; the plist of 0.1.x: exactly these two, summed over the nodes
        (ok (null (set-exclusive-or (loop for key in statistics by #'cddr collect key)
                                    '(:iterations :pivots))))
        (ok (counter-p (getf statistics :iterations)))
        (ok (counter-p (getf statistics :pivots)))
        (ok (counter-p nodes))
        (ok (> nodes 1))
        ;; every node takes at least the iteration that answers it
        (ok (>= (getf statistics :iterations) nodes))
        (ok (<= (getf statistics :pivots) (getf statistics :iterations)))))))

(deftest nodes-before-and-after-solves
  (let ((backend (make-instance 'simplex-backend)))
    (ok (eql (simplex-backend-nodes backend) 0))
    ;; a problem with no integer variable is one node
    (dolist (problem (list (beale-problem)
                           (constructed-problem :optimal 1 12 16)
                           (constructed-problem :infeasible 1 12 16)
                           (constructed-problem :unbounded 1 12 16)
                           (make-problem :variables '(x))))
      (solve problem :backend backend)
      (ok (eql (simplex-backend-nodes backend) 1)))
    ;; of the last solve, not a total
    (solve (wedge-problem '(y x)) :backend backend)
    (ok (eql (simplex-backend-nodes backend) 5))
    (solve (tenths-problem 25) :backend backend)
    (ok (eql (simplex-backend-nodes backend) 3))
    (solve (chvatal-problem) :backend backend)
    (ok (eql (simplex-backend-nodes backend) 1)))
  (ok (signals (setf *sink* (simplex-backend-nodes :not-a-backend)) 'type-error)))

(deftest statistics-of-a-search-are-of-the-last-solve
  (flet ((after (&rest problems)
           (let ((backend (make-instance 'simplex-backend)))
             (dolist (problem problems)
               (solve problem :backend backend))
             (list (simplex-backend-statistics backend) (simplex-backend-nodes backend)))))
    (ok (equal (after (four-item-knapsack) (wedge-problem '(y x)))
               (after (wedge-problem '(y x)))))
    (ok (equal (after (wedge-problem '(y x)) (chvatal-problem) (four-item-knapsack))
               (after (four-item-knapsack))))
    (ok (equal (after (four-item-knapsack) (chvatal-problem))
               (after (chvatal-problem))))))
