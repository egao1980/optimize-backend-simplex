(in-package #:optimize-backend-simplex/tests)

;;; 0.2.0: the three ways a search ends early, and what it returns then.
;;;
;;; - The protocol's :BUDGET counts simplex iterations over all nodes and
;;;   asks before it gives up (SIGNAL-BUDGET-EXCEEDED, STORE-VALUE).
;;; - :NODE-LIMIT and :TIME-LIMIT are options of the backend and end the
;;;   search without a condition. Both are checked before a node is solved,
;;;   the root included: :NODE-LIMIT n lets n nodes be solved, :TIME-LIMIT 0
;;;   none.
;;;
;;; Stopped with an incumbent the answer is :FEASIBLE with a bound, without
;;; one :BUDGET. There is no gap option: whether a :FEASIBLE answer will do
;;; is the caller's purpose, stated as acceptance criteria.

(defun status-rank (status)
  (ecase status (:budget 0) (:feasible 1) (:optimal 2)))

(defun expect-honest-answer (problem solution optimum root-bound)
  "SOLUTION is an answer to PROBLEM, whose optimum is OPTIMUM and whose
relaxation has ROOT-BOUND, from a search that may have been cut short."
  (let ((status (solution-status solution))
        (objective (solution-objective solution))
        (bound (solution-bound solution)))
    (ok (member status '(:optimal :feasible :budget)))
    (ok (eq (solution-problem solution) problem))
    (ok (solution-exact-p solution))
    (case status
      (:optimal
       (ok (eql objective optimum))
       (ok (eql bound optimum))
       (ok (eql (solution-gap solution) 0))
       (expect-integer-point problem solution))
      (:feasible
       (expect-integer-point problem solution)
       (ok (equal (solution-certificate solution)
                  (list :feasible :values (solution-values solution))))
       (ok (null (solution-duals solution)))
       ;; the objective on one side of the optimum, the bound on the other,
       ;; and never looser than the relaxation's
       (ok (not (better-p problem objective optimum)))
       (ok (rationalp bound))
       (ok (not (better-p problem optimum bound)))
       (ok (not (better-p problem bound root-bound)))
       (ok (eql (solution-gap solution) (abs (- objective bound)))))
      (:budget
       (ok (null (solution-values solution)))
       (ok (null objective))
       (ok (null (solution-duals solution)))
       (ok (null (solution-certificate solution)))
       (ok (null (solution-gap solution)))
       (when bound
         (ok (rationalp bound))
         (ok (not (better-p problem optimum bound)))
         (ok (not (better-p problem bound root-bound))))))))

(defun limit-problem (name)
  "Three values: a problem that needs a search, its optimum and the
objective of its relaxation."
  (ecase name
    (four-items (values (four-item-knapsack) 21 22))
    (triangle (values (cover-problem '((0 2) (0 1) (1 2)) '(1 1 1)) 2 3/2))
    (wedge (values (wedge-problem '(y x)) 1 2))
    (mixed (values (make-problem
                    :variables '((n :kind :integer :lower 0 :upper 3) (y :lower 0))
                    :constraints '((:constraint cap (<= (* 2 n) 5))
                                   (:constraint link (<= (* 3 y) (+ 2 n))))
                    :objective '(:maximize (+ n y)))
                   10/3 4))
    (knapsack-12 (multiple-value-bind (problem optimum) (seeded-knapsack 4 12)
                   (values problem optimum (relaxed-objective problem))))
    (within-a-load (let* ((costs (seeded-table 5 6 20))
                          (loads (seeded-table 105 6 9))
                          (problem (assignment-problem costs loads 18)))
                     (values problem
                             (assignment-optimum costs loads 18)
                             (relaxed-objective problem))))))

(defun search-size (problem)
  "Two values: the iterations and the nodes of PROBLEM's whole search."
  (multiple-value-bind (solution backend) (solve-fresh problem)
    (declare (ignore solution))
    (values (getf (simplex-backend-statistics backend) :iterations)
            (simplex-backend-nodes backend))))

;;; The protocol's budget: simplex iterations over all nodes

(deftest budget-zero-runs-out-before-the-root
  (multiple-value-bind (solution ran-out backend) (budget-run (four-item-knapsack) 0 nil)
    (ok (eq (solution-status solution) :budget))
    (ok (null (solution-values solution)))
    (ok (null (solution-bound solution)))
    (ok (= ran-out 1))
    (ok (eql (simplex-backend-nodes backend) 0))))

(deftest-parametrize the-budget-of-a-search-is-counted-in-iterations
    ((name) :rows '((four-items) (triangle) (wedge) (mixed) (knapsack-12) (within-a-load)))
  (multiple-value-bind (problem optimum root-bound) (limit-problem name)
    (multiple-value-bind (iterations nodes) (search-size problem)
      (let ((values (solution-values (solve-fresh problem))))
        (ok (> nodes 1))
        (ok (> iterations nodes))
        ;; a budget of exactly the iterations of all the nodes is enough
        (multiple-value-bind (solution ran-out backend) (budget-run problem iterations nil)
          (ok (eq (solution-status solution) :optimal))
          (ok (eql (solution-objective solution) optimum))
          (ok (zerop ran-out))
          (ok (= (getf (simplex-backend-statistics backend) :iterations) iterations))
          (ok (= (simplex-backend-nodes backend) nodes)))
        ;; one below runs out, in the last node: an honest answer, not the
        ;; proven one
        (multiple-value-bind (solution ran-out backend) (budget-run problem (1- iterations) nil)
          (ok (member (solution-status solution) '(:feasible :budget)))
          (expect-honest-answer problem solution optimum root-bound)
          (ok (= ran-out 1))
          (ok (= (getf (simplex-backend-statistics backend) :iterations) (1- iterations)))
          (ok (= (simplex-backend-nodes backend) (1- nodes))))
        ;; allowed one step at a time, it runs out once per iteration and
        ;; ends where the search without a budget does
        (multiple-value-bind (solution ran-out backend) (budget-run problem 0 1)
          (expect-found-by-search problem solution optimum)
          (ok (equal (solution-values solution) values))
          (ok (= ran-out iterations))
          (ok (= (simplex-backend-nodes backend) nodes)))
        ;; STORE-VALUE goes on with the same search
        (multiple-value-bind (solution ran-out backend) (budget-run problem (floor iterations 2) 7)
          (expect-found-by-search problem solution optimum)
          (ok (equal (solution-values solution) values))
          (ok (= ran-out (ceiling (- iterations (floor iterations 2)) 7)))
          (ok (= (getf (simplex-backend-statistics backend) :iterations) iterations))
          (ok (= (simplex-backend-nodes backend) nodes)))))))

(deftest-parametrize every-budget-gives-an-honest-answer
    ((name) :rows '((four-items) (triangle) (wedge) (mixed)))
  (multiple-value-bind (problem optimum root-bound) (limit-problem name)
    (let* ((iterations (search-size problem))
           (statuses
             (loop for budget from 0 to (1+ iterations)
                   collect (let ((solution (budget-run problem budget nil)))
                             (expect-honest-answer problem solution optimum root-bound)
                             (solution-status solution)))))
      ;; a larger budget never gives a worse status
      (ok (apply #'<= (mapcar #'status-rank statuses)))
      (ok (eq (first statuses) :budget))
      ;; proven exactly from the budget that covers the whole search
      (ok (eql (position :optimal statuses) iterations))
      ;; and before that, from the first incumbent on, the best so far
      (ok (member :feasible statuses)))))

(deftest store-value-reaches-the-optimum-of-a-larger-search
  (multiple-value-bind (problem optimum) (seeded-knapsack 1 20)
    (let ((iterations (search-size problem)))
      (ok (> iterations 1000))
      (multiple-value-bind (solution ran-out) (budget-run problem 500 500)
        (ok (eq (solution-status solution) :optimal))
        (ok (eql (solution-objective solution) optimum))
        (expect-integer-point problem solution)
        (ok (= ran-out (1- (ceiling iterations 500))))))))

;;; :NODE-LIMIT

(defun limited (problem &rest initargs)
  "PROBLEM on a fresh backend made with INITARGS. Three values: the
solution, the backend, and how often OPTIMIZE-BUDGET-EXCEEDED was
signalled."
  (let ((backend (apply #'make-instance 'simplex-backend initargs))
        (signalled 0))
    (values (handler-bind ((optimize-budget-exceeded
                             (lambda (condition)
                               (declare (ignore condition))
                               (incf signalled))))
              (solve problem :backend backend))
            backend
            signalled)))

(deftest the-limits-and-their-readers
  (let ((backend (make-instance 'simplex-backend)))
    (ok (null (simplex-backend-node-limit backend)))
    (ok (null (simplex-backend-time-limit backend))))
  (let ((backend (make-instance 'simplex-backend :node-limit 40 :time-limit 5/2)))
    (ok (eql (simplex-backend-node-limit backend) 40))
    (ok (eql (simplex-backend-time-limit backend) 5/2)))
  (let ((backend (make-instance 'simplex-backend :node-limit nil :time-limit nil)))
    (ok (null (simplex-backend-node-limit backend)))
    (ok (null (simplex-backend-time-limit backend))))
  (ok (eql (simplex-backend-node-limit (make-instance 'simplex-backend :node-limit 0)) 0))
  (ok (eql (simplex-backend-time-limit (make-instance 'simplex-backend :time-limit 0)) 0))
  (ok (eql (simplex-backend-time-limit (make-instance 'simplex-backend :time-limit 0.5d0))
           0.5d0)))

(deftest-parametrize a-limit-that-is-not-one-is-a-type-error
    ((initargs)
     :rows '(((:node-limit -1)) ((:node-limit 3/2)) ((:node-limit 2.0)) ((:node-limit :none))
             ((:time-limit -1)) ((:time-limit -0.5d0)) ((:time-limit :soon))
             ((:time-limit #c(1 1)))))
  (ok (signals (setf *sink* (apply #'make-instance 'simplex-backend initargs))
               'type-error)))

(deftest-parametrize the-node-limit-is-counted-in-nodes
    ((name) :rows '((four-items) (triangle) (wedge) (mixed) (knapsack-12) (within-a-load)))
  (multiple-value-bind (problem optimum root-bound) (limit-problem name)
    (multiple-value-bind (iterations nodes) (search-size problem)
      (let ((statuses
              (loop for limit from 0 to (1+ nodes)
                    collect (multiple-value-bind (solution backend signalled)
                                (limited problem :node-limit limit)
                              (expect-honest-answer problem solution optimum root-bound)
                              ;; no condition, and no more nodes than allowed
                              (ok (zerop signalled))
                              (ok (= (simplex-backend-nodes backend) (min limit nodes)))
                              (ok (<= (getf (simplex-backend-statistics backend) :iterations)
                                      iterations))
                              (list (solution-status solution) (solution-bound solution))))))
        (ok (apply #'<= (mapcar #'status-rank (mapcar #'first statuses))))
        ;; no node: nothing is known
        (ok (equal (first statuses) '(:budget nil)))
        ;; the root alone: its bound, and no integer point yet
        (ok (equal (second statuses) (list :budget root-bound)))
        ;; proven exactly from the limit that covers the whole search
        (ok (eql (position :optimal statuses :key #'first) nodes))
        (ok (member :feasible statuses :key #'first))))))

(deftest the-node-limit-shows-which-child-is-first
  ;; the child on the side nearer the fractional value first; a tie goes down
  (flet ((after-two (tenths)
           (multiple-value-bind (solution backend) (solve-fresh (tenths-problem tenths)
                                                                :node-limit 2)
             (list (solution-status solution) (solution-values solution)
                   (solution-bound solution) (simplex-backend-nodes backend)))))
    ;; 23/10: x <= 2 first, an integer point; x >= 3 waits with the root's bound
    (ok (equal (after-two 23) '(:feasible ((x . 2)) 23/10 2)))
    ;; 5/2: a tie, down
    (ok (equal (after-two 25) '(:feasible ((x . 2)) 5/2 2)))
    ;; 27/10: x >= 3 first, infeasible; x <= 2 waits
    (ok (equal (after-two 27) '(:budget nil 27/10 2)))))

(deftest the-node-limit-shows-best-bound-first
  ;; The wedge with y first. Depth first to the first incumbent: the root
  ;; (2), y <= 0 (3/2), x <= 1 (the point (1, 0), 1). Two nodes wait: y >= 1
  ;; with the bound 2 and x >= 2, deeper and newer, with 3/2. Best bound
  ;; first takes y >= 1, which is infeasible, and the bound falls to 3/2.
  (flet ((after (limit)
           (let ((solution (solve-fresh (wedge-problem '(y x)) :node-limit limit)))
             (list (solution-status solution) (solution-values solution)
                   (solution-bound solution) (solution-gap solution)))))
    (ok (equal (after 1) '(:budget nil 2 nil)))
    (ok (equal (after 2) '(:budget nil 2 nil)))
    (ok (equal (after 3) '(:feasible ((y . 0) (x . 1)) 2 1)))
    (ok (equal (after 4) '(:feasible ((y . 0) (x . 1)) 3/2 1/2)))
    (ok (equal (after 5) '(:optimal ((y . 0) (x . 1)) 1 0)))))

(deftest limits-on-a-problem-without-integer-variables
  ;; one node: a limit of one changes nothing
  (dolist (problem (list (chvatal-problem)
                         (constructed-problem :infeasible 2 12 16)
                         (constructed-problem :unbounded 2 12 16)))
    (ok (equal (record-of problem :node-limit 1 :time-limit 3600)
               (record-of problem))))
  ;; none: nothing is solved
  (multiple-value-bind (solution backend signalled) (limited (chvatal-problem) :node-limit 0)
    (ok (eq (solution-status solution) :budget))
    (ok (null (solution-certificate solution)))
    (ok (zerop signalled))
    (ok (equal (simplex-backend-statistics backend) '(:iterations 0 :pivots 0)))
    (ok (eql (simplex-backend-nodes backend) 0))))

;;; :TIME-LIMIT

(deftest-parametrize no-time-is-no-answer
    ((name) :rows '((four-items) (triangle) (root) (thirds) (strip) (continuous)))
  (let ((problem (ecase name
                   (four-items (four-item-knapsack))
                   (triangle (cover-problem '((0 2) (0 1) (1 2)) '(1 1 1)))
                   (root (assignment-problem '((9 2 7) (6 4 3) (5 8 1))))
                   (thirds (thirds-problem '(:maximize n)))
                   (strip (determinism-problem 'strip))
                   (continuous (chvatal-problem)))))
    (dolist (limit '(0 0.0d0))
      (multiple-value-bind (solution backend signalled) (limited problem :time-limit limit)
        (ok (eq (solution-status solution) :budget))
        (ok (eq (solution-problem solution) problem))
        (ok (null (solution-values solution)))
        (ok (null (solution-certificate solution)))
        (ok (null (solution-bound solution)))
        (ok (zerop signalled))
        (ok (eql (simplex-backend-nodes backend) 0))
        (ok (equal (simplex-backend-statistics backend) '(:iterations 0 :pivots 0)))))))

(deftest-parametrize time-enough-changes-nothing
    ((name) :rows '((four-items) (triangle) (knapsack-20) (thirds) (strip) (generated)))
  (let ((problem (determinism-problem name)))
    (ok (equal (record-of problem :time-limit 3600) (record-of problem)))
    (ok (equal (record-of problem :time-limit 3600 :node-limit 100000) (record-of problem)))))

;;; Unbounded integer variables: the search need not end, the limits do

(defun diagonal-problem (&optional objective)
  "2x - 2y = 1 over free integers: the relaxation is a line, no integer
point is on it, and no finite search shows that."
  (make-problem :variables '((x :kind :integer) (y :kind :integer))
                :constraints '((:constraint odd (= (- (* 2 x) (* 2 y)) 1)))
                :objective objective))

(deftest-parametrize a-search-without-end-is-ended-by-a-limit
    ((objective) :rows '((nil) ((:minimize x)) ((:maximize (+ x y)))))
  (let ((problem (diagonal-problem objective)))
    (multiple-value-bind (solution backend signalled) (limited problem :node-limit 25)
      (ok (eq (solution-status solution) :budget))
      (ok (null (solution-values solution)))
      (ok (null (solution-certificate solution)))
      (ok (null (solution-bound solution)))
      (ok (zerop signalled))
      (ok (eql (simplex-backend-nodes backend) 25)))
    (multiple-value-bind (solution ran-out) (budget-run problem 200 nil)
      (ok (eq (solution-status solution) :budget))
      (ok (null (solution-values solution)))
      (ok (= ran-out 1)))))

;;; Good enough: a stopped answer and the caller's purpose

(defun first-unproven-answer (problem)
  "The answer of the smallest :NODE-LIMIT that leaves PROBLEM's search with
an incumbent; NIL when no limit does."
  (loop for limit from 1 to 200
        do (let ((solution (solve-fresh problem :node-limit limit)))
             (case (solution-status solution)
               (:feasible (return solution))
               (:optimal (return nil))))))

(deftest-parametrize acceptance-of-a-stopped-answer
    ((name) :rows '((four-items) (wedge) (knapsack-12) (within-a-load)))
  (multiple-value-bind (problem optimum) (limit-problem name)
    (let* ((unproven (first-unproven-answer problem))
           (gap (and unproven (solution-gap unproven)))
           (proven (solve-fresh problem))
           (proven-only (extend-criteria *default-criteria*
                                         :goal '(and (:status :optimal) (not (:contradicted))))))
      (ok unproven)
      (ok (and (rationalp gap) (plusp gap)))
      ;; by default an integer point that breaks nothing is an answer
      (ok (eq t (judgement-accepted-p (judge unproven))))
      (ok (eq (accept unproven) unproven))
      ;; a purpose that allows this gap takes it, one that allows half of it
      ;; does not
      (ok (eq t (judgement-accepted-p (judge unproven :facts `((:at-most :gap 0 ,gap))))))
      (ok (null (judgement-accepted-p (judge unproven :facts `((:at-most :gap 0 ,(/ gap 2)))))))
      (ok (signals (setf *sink* (accept unproven :facts `((:at-most :gap 0 ,(/ gap 2)))))
                   'optimize-not-accepted))
      ;; proven or nothing
      (ok (null (judgement-accepted-p (judge unproven :criteria proven-only))))
      ;; the whole search passes all of them: its gap is 0
      (ok (eql (solution-objective proven) optimum))
      (ok (eq t (judgement-accepted-p (judge proven :facts '((:at-most :gap 0 0))))))
      (ok (eq t (judgement-accepted-p (judge proven :criteria proven-only))))
      (ok (eq (accept proven :facts '((:at-most :gap 0 0))) proven)))))
