(in-package #:optimize-backend-simplex)

;;; optimize-backend-simplex: an exact rational simplex on a condensed
;;; dictionary, and branch and bound over it.
;;;
;;; The protocol's normal form is kept as it is: every variable is free and
;;; every bound is a row. Row i, a_i . x REL b_i, gets one slack
;;;
;;;     t_i = s_i (a_i . x - b_i)      s_i = -1 on <=, +1 on >= and =
;;;
;;; which must be >= 0 on an inequality and = 0 on an equality. There are no
;;; split variables and no artificials. The dictionary writes each basic
;;; variable as an affine function of the nonbasic ones, which all sit at 0;
;;; it starts with the slacks basic and the variables nonbasic. Every row of
;;; it, the objective row included, is an identity in x, so the values, the
;;; duals, the Farkas multipliers and the ray are each read from one row.
;;;
;;; One loop: each pass is one counted step that either pivots or answers.
;;; While a basic slack is out of its range the pass repairs the one of
;;; smallest index (the rule of Dutertre and de Moura's CHECK, which
;;; terminates); once none is, it is the primal simplex under Bland's rule.
;;;
;;; Integer variables: a node of the search is the problem's rows and some
;;; branches, more rows of the same form, solved from the start. Rows that
;;; are not the problem's never reach an answer: only the root's duals and
;;; multipliers are read. The search is depth first until it has an integer
;;; point, then best bound first. Every comparison is exact, and no decision
;;; reads a clock or the order of a hash table.

;;; The region (0.3.0): bounds and entailment take the same passes on one
;;; dictionary that reaches feasibility once; see the end of this file.

(defclass simplex-backend ()
  ((statistics :initform (list :iterations 0 :pivots 0)
               :type list
               :accessor backend-statistics
               :documentation "(:iterations n :pivots n) of the last call: a solve, or
an operation on the region.")
   (nodes :initform 0
          :type (integer 0)
          :accessor backend-nodes
          :documentation "The relaxations solved to an answer by the last call.")
   (node-limit :initarg :node-limit
               :initform nil
               :reader simplex-backend-node-limit
               :documentation "NIL, or the most relaxations one solve may solve.")
   (time-limit :initarg :time-limit
               :initform nil
               :reader simplex-backend-time-limit
               :documentation "NIL, or the seconds after which a solve starts
no further relaxation."))
  (:documentation "Exact rational simplex for linear problems, with branch and
bound for integer variables: no floats, no tolerance. Terminates on
degenerate problems, and on integer problems whose integer variables are all
bounded. An answer of the relaxation itself has its certificate: duals with
:OPTIMAL, Farkas multipliers with :INFEASIBLE, a point and a ray with
:UNBOUNDED. An optimum found by search has the certificate of its point. One
budget step per simplex iteration, over all nodes. :NODE-LIMIT and
:TIME-LIMIT end a solve without a condition. Bounds and entailment on the
region of a problem are its own (:BOUNDS): one feasibility phase for an
operation, one budget over it, evidence always."))

(defmethod shared-initialize :after ((backend simplex-backend) slot-names &key)
  (declare (ignore slot-names))
  (with-slots (node-limit time-limit) backend
    (check-type node-limit (or null (integer 0)))
    (check-type time-limit (or null (real 0)))))

(defmethod backend-capabilities ((backend simplex-backend))
  (list :linear :integer :exact :duals :certificate :bounds))

(defstruct (dictionary (:constructor %make-dictionary) (:copier nil) (:predicate nil))
  "The simplex dictionary of one solve. Variable ids: 0 to n-1 are the
problem's variables in declaration order, n+i is the slack of row i."
  ;; the problem's variable names, by id
  (names #() :type simple-vector)
  ;; per protocol row i: its id and the sign s_i of its slack
  (row-ids #() :type simple-vector)
  (signs #() :type simple-vector)
  ;; by variable id: :FREE (a variable), :NONNEG (the slack of an
  ;; inequality), :FIXED (the slack of an equality, which must be 0)
  (kinds #() :type simple-vector)
  ;; ROWS[k] is a vector of n coefficients, one per nonbasic column, then the
  ;; constant: BASIS[k] = sum_j ROWS[k][j] NONBASIS[j] + ROWS[k][n]
  (rows #() :type simple-vector)
  ;; the same shape for the objective, as a minimisation: SENSE * objective
  ;; (without its constant) = sum_j OBJECTIVE[j] NONBASIS[j] + OBJECTIVE[n]
  (objective #() :type simple-vector)
  (basis #() :type simple-vector)
  (nonbasis #() :type simple-vector)
  ;; -1 when the problem maximises, else +1
  (sense 1 :type (member -1 1)))

(defun make-dictionary (problem &key (rows (problem-rows problem)) (objective-p t))
  "The starting dictionary of PROBLEM: the slacks basic, the variables
nonbasic at 0. ROWS are the rows to use, in the form of PROBLEM-ROWS; without
OBJECTIVE-P the objective is left out."
  (let* ((names (map 'simple-vector #'variable-name (problem-variables problem)))
         (n (length names))
         (index (make-hash-table :test #'eq :size (max 1 n)))
         (m (length rows))
         (row-ids (make-array m))
         (signs (make-array m))
         (kinds (make-array (+ n m) :initial-element :free))
         (dictionary-rows (make-array m))
         (basis (make-array m))
         (nonbasis (make-array n))
         (objective (make-array (1+ n) :initial-element 0)))
    (dotimes (j n)
      (setf (gethash (svref names j) index) j
            (svref nonbasis j) j))
    (loop for (id relation terms rhs) in rows
          for i from 0
          for sign = (if (eq relation '<=) -1 1)
          for row = (make-array (1+ n) :initial-element 0)
          do (loop for (name . coefficient) in terms
                   do (incf (svref row (gethash name index)) (* sign coefficient)))
             (setf (svref row n) (- (* sign rhs))
                   (svref row-ids i) id
                   (svref signs i) sign
                   (svref kinds (+ n i)) (if (eq relation '=) :fixed :nonneg)
                   (svref dictionary-rows i) row
                   (svref basis i) (+ n i)))
    (multiple-value-bind (sense terms) (problem-objective-terms problem)
      (let ((sigma (if (eq sense :maximize) -1 1)))
        (when objective-p
          (loop for (name . coefficient) in terms
                do (incf (svref objective (gethash name index)) (* sigma coefficient))))
        (%make-dictionary :names names :row-ids row-ids :signs signs :kinds kinds
                          :rows dictionary-rows :objective objective
                          :basis basis :nonbasis nonbasis :sense sigma)))))

(defun choose-step (dictionary)
  "What the next pass does, from DICTIONARY alone. Three values:
:PIVOT row column; :OPTIMAL; :INFEASIBLE row tau, the row whose basic slack
cannot be brought into range and the direction (+1 up, -1 down) it would
have to move; or :UNBOUNDED column delta, the nonbasic column that improves
for ever and the direction it moves."
  (let* ((rows (dictionary-rows dictionary))
         (basis (dictionary-basis dictionary))
         (nonbasis (dictionary-nonbasis dictionary))
         (kinds (dictionary-kinds dictionary))
         (objective (dictionary-objective dictionary))
         (m (length rows))
         (n (length nonbasis)))
    ;; Feasibility: the basic slack of smallest id that is out of its range
    ;; leaves for the nonbasic variable of smallest id that can move it the
    ;; right way.
    (let ((leaving nil) (leaving-id nil))
      (dotimes (k m)
        (let ((id (svref basis k))
              (constant (svref (svref rows k) n)))
          (when (and (ecase (svref kinds id)
                       (:free nil)
                       (:nonneg (minusp constant))
                       (:fixed (not (zerop constant))))
                     (or (null leaving) (< id leaving-id)))
            (setf leaving k leaving-id id))))
      (when leaving
        (let* ((row (svref rows leaving))
               (tau (if (minusp (svref row n)) 1 -1))
               (entering nil) (entering-id nil))
          (dotimes (j n)
            (let ((id (svref nonbasis j))
                  (coefficient (svref row j)))
              (when (and (ecase (svref kinds id)
                           (:free (not (zerop coefficient)))
                           (:nonneg (if (= tau 1) (plusp coefficient) (minusp coefficient)))
                           (:fixed nil))
                         (or (null entering) (< id entering-id)))
                (setf entering j entering-id id))))
          (return-from choose-step
            (if entering
                (values :pivot leaving entering)
                (values :infeasible leaving tau))))))
    ;; Optimality, Bland's rule: the nonbasic variable of smallest id that
    ;; improves the objective enters; the ratio test picks the row, ties to
    ;; the basic variable of smallest id.
    (let ((entering nil) (entering-id nil) (delta 1))
      (dotimes (j n)
        (let ((id (svref nonbasis j))
              (cost (svref objective j)))
          (when (and (ecase (svref kinds id)
                       (:free (not (zerop cost)))
                       (:nonneg (minusp cost))
                       (:fixed nil))
                     (or (null entering) (< id entering-id)))
            (setf entering j entering-id id
                  delta (if (plusp cost) -1 1)))))
      (unless entering
        (return-from choose-step :optimal))
      (let ((leaving nil) (leaving-id nil) (best nil))
        (dotimes (k m)
          (let* ((row (svref rows k))
                 (id (svref basis k))
                 (coefficient (svref row entering))
                 (ratio (ecase (svref kinds id)
                          (:free nil)
                          (:nonneg (when (if (= delta 1) (minusp coefficient) (plusp coefficient))
                                     (/ (svref row n) (abs coefficient))))
                          (:fixed (unless (zerop coefficient) 0)))))
            (when (and ratio
                       (or (null leaving)
                           (< ratio best)
                           (and (= ratio best) (< id leaving-id))))
              (setf leaving k leaving-id id best ratio))))
        (if leaving
            (values :pivot leaving entering)
            (values :unbounded entering delta))))))

(defun pivot (dictionary r q)
  "Exchange the basic variable of row R with the nonbasic one of column Q."
  (let* ((rows (dictionary-rows dictionary))
         (n (length (dictionary-nonbasis dictionary)))
         (row (svref rows r))
         (inverse (/ (svref row q))))
    ;; row R solved for the entering variable
    (dotimes (j (1+ n))
      (let ((value (svref row j)))
        (unless (or (= j q) (zerop value))
          (setf (svref row j) (- (* value inverse))))))
    (setf (svref row q) inverse)
    ;; and substituted into every other row
    (flet ((substitute-into (other)
             (let ((factor (svref other q)))
               (unless (zerop factor)
                 (setf (svref other q) 0)
                 (dotimes (j (1+ n))
                   (let ((value (svref row j)))
                     (unless (zerop value)
                       (incf (svref other j) (* factor value)))))))))
      (dotimes (k (length rows))
        (unless (= k r)
          (substitute-into (svref rows k))))
      (substitute-into (dictionary-objective dictionary)))
    (rotatef (svref (dictionary-basis dictionary) r)
             (svref (dictionary-nonbasis dictionary) q))
    dictionary))

;;; Answers, back in the problem's terms: alists by variable name or row id.
;;; MAKE-SOLUTION orders them and drops the zeros.

(defun dictionary-point (dictionary)
  "The value of every variable at the current vertex."
  (let* ((names (dictionary-names dictionary))
         (n (length names))
         (rows (dictionary-rows dictionary))
         (basis (dictionary-basis dictionary))
         (values (make-array n :initial-element 0)))
    (dotimes (k (length rows))
      (let ((id (svref basis k)))
        (when (< id n)
          (setf (svref values id) (svref (svref rows k) n)))))
    (loop for name across names
          for value across values
          collect (cons name value))))

(defun dictionary-duals (dictionary)
  "The duals at an optimal dictionary. Its objective row reads
sense * c . x = constant + sum d_i t_i over the nonbasic slacks, an identity
in x, so y_i = sense * s_i * d_i."
  (let ((n (length (dictionary-names dictionary)))
        (nonbasis (dictionary-nonbasis dictionary))
        (objective (dictionary-objective dictionary))
        (signs (dictionary-signs dictionary))
        (row-ids (dictionary-row-ids dictionary))
        (sense (dictionary-sense dictionary)))
    (loop for id across nonbasis
          for cost across objective     ; the constant, last, is not reached
          unless (or (< id n) (zerop cost))
            collect (cons (svref row-ids (- id n))
                          (* sense (svref signs (- id n)) cost)))))

(defun dictionary-multipliers (dictionary r tau)
  "Farkas multipliers from row R, whose basic slack is out of range and can
not move in direction TAU. The row is the identity
t_r - sum a_j t_j = constant over nonbasic slacks; times -TAU it reads
0 <= a negative number."
  (let* ((n (length (dictionary-names dictionary)))
         (nonbasis (dictionary-nonbasis dictionary))
         (row (svref (dictionary-rows dictionary) r))
         (signs (dictionary-signs dictionary))
         (row-ids (dictionary-row-ids dictionary))
         (own (- (svref (dictionary-basis dictionary) r) n)))
    (cons (cons (svref row-ids own) (- (* tau (svref signs own))))
          (loop for id across nonbasis
                for coefficient across row
                unless (or (< id n) (zerop coefficient))
                  collect (cons (svref row-ids (- id n))
                                (* tau coefficient (svref signs (- id n))))))))

(defun dictionary-ray (dictionary q delta)
  "The direction in which the variables move when nonbasic column Q moves
by DELTA and nothing stops it."
  (let* ((names (dictionary-names dictionary))
         (n (length names))
         (rows (dictionary-rows dictionary))
         (basis (dictionary-basis dictionary))
         (entering (svref (dictionary-nonbasis dictionary) q))
         (ray '()))
    (when (< entering n)
      (push (cons (svref names entering) delta) ray))
    (dotimes (k (length rows) ray)
      (let ((id (svref basis k)))
        (when (< id n)
          (push (cons (svref names id) (* delta (svref (svref rows k) q))) ray))))))

(defun dictionary-bound (dictionary)
  "The objective at the current vertex, as DICTIONARY has it: minimised,
without its constant."
  (let ((objective (dictionary-objective dictionary)))
    (svref objective (1- (length objective)))))

;;; Branch and bound

(defstruct (tally (:copier nil) (:predicate nil))
  "What one solve counts, over all its nodes; or one operation on the region."
  ;; the caller's budget, and the steps left of it; NIL: no budget
  (budget nil :type (or null (integer 0)))
  (left nil :type (or null (integer 0)))
  (iterations 0 :type (integer 0))
  (pivots 0 :type (integer 0))
  ;; the relaxations solved to an answer
  (nodes 0 :type (integer 0)))

(defun run-dictionary (dictionary tally)
  "Pivot DICTIONARY until it answers. The values of CHOOSE-STEP that say how:
:OPTIMAL; :INFEASIBLE row tau; :UNBOUNDED column delta. NIL when the budget
ran out and no handler allowed more steps."
  (loop
    ;; The budget is a gate in front of the pass: it never changes what the
    ;; pass does.
    (when (eql (tally-left tally) 0)
      (let ((more (signal-budget-exceeded (tally-budget tally))))
        (if more
            (setf (tally-left tally) more)
            (return nil))))
    (when (tally-left tally)
      (decf (tally-left tally)))
    (incf (tally-iterations tally))
    (multiple-value-bind (action a b) (choose-step dictionary)
      (cond ((eq action :pivot)
             (pivot dictionary a b)
             (incf (tally-pivots tally)))
            (t
             (incf (tally-nodes tally))
             (return (values action a b)))))))

(defstruct (node (:copier nil) (:predicate nil))
  "A relaxation of the search: the problem's rows and some branches."
  ;; rows ((:branch name relation) relation ((name . 1)) integer), at most one
  ;; for each variable and relation
  (branches nil :type list)
  (depth 0 :type (integer 0))
  ;; the DICTIONARY-BOUND of the parent, which no point of this node beats;
  ;; NIL at the root and in a search without an objective
  (bound nil :type (or null rational)))

(defun child-node (parent name relation limit bound)
  "PARENT with the branch NAME RELATION LIMIT, which is tighter than the one
on the same side it replaces."
  (let ((id (list :branch name relation)))
    (make-node :branches (cons (list id relation (list (cons name 1)) limit)
                               (remove id (node-branches parent) :key #'first :test #'equal))
               :depth (1+ (node-depth parent))
               :bound bound)))

(defun branching-variable (problem point)
  "The integer variable whose value in POINT has the fractional part nearest
1/2, the first declared of several, and that value. POINT is not integral."
  (let ((best nil) (best-value nil) (best-distance 1/2))
    (dolist (name (problem-integer-variables problem) (values best best-value))
      (let* ((value (cdr (assoc name point :test #'eq)))
             (distance (abs (- (mod value 1) 1/2))))
        (when (< distance best-distance)
          (setf best name best-value value best-distance distance))))))

(defun child-nodes (problem parent point bound)
  "The two children of PARENT, whose relaxation has its optimum BOUND at
POINT: first the one on the side nearer the branching variable's value, the
lower one on a tie."
  (multiple-value-bind (name value) (branching-variable problem point)
    (multiple-value-bind (floor fraction) (floor value)
      (let ((down (child-node parent name '<= floor bound))
            (up (child-node parent name '>= (1+ floor) bound)))
        (if (<= fraction 1/2)
            (list down up)
            (list up down))))))

(defun best-open-node (open)
  "The node of OPEN, newest first, with the best bound; of several the
deepest, then the oldest."
  (flet ((before-p (a b)
           (or (< (node-bound a) (node-bound b))
               (and (= (node-bound a) (node-bound b))
                    (> (node-depth a) (node-depth b))))))
    ;; an older node wins a tie
    (reduce (lambda (best node) (if (before-p best node) best node)) open)))

(defun branch-and-bound (backend problem rows tally start)
  "The answer to PROBLEM, whose PROBLEM-ROWS are ROWS; START is the real time
at which the solve began. A problem without integer variables is answered by
its root. Every integer point better than the incumbent is a point of NODE or
of a node in OPEN, so an empty OPEN proves the answer."
  (let ((node-limit (simplex-backend-node-limit backend))
        (time-limit (simplex-backend-time-limit backend))
        (node (make-node))
        ;; the nodes that wait, newest first, all better than the incumbent
        (open '())
        (incumbent nil) (incumbent-bound nil)
        ;; of the root, when it was solved and has an optimum
        (root-bound nil)
        ;; of the root, when it is unbounded: from then on any integer point
        ;; will do
        (ray nil))
    (multiple-value-bind (sense terms constant) (problem-objective-terms problem)
      (declare (ignore terms))
      (let ((objective-p (and sense t)))
        (labels ((limit-reached-p ()
                   (or (and node-limit (>= (tally-nodes tally) node-limit))
                       (and time-limit
                            (>= (/ (- (get-internal-real-time) start)
                                   internal-time-units-per-second)
                                time-limit))))
                 (objective-value (bound)
                   (+ (if (eq sense :maximize) (- bound) bound) constant))
                 (stopped ()
                   ;; NODE has not been answered: it is still open
                   (cond (incumbent
                          (make-solution problem :feasible
                                         :values incumbent
                                         :bound (objective-value
                                                 (reduce #'min open :key #'node-bound
                                                                    :initial-value (node-bound node)))))
                         (root-bound
                          (make-solution problem :budget :bound (objective-value root-bound)))
                         (t (make-solution problem :budget)))))
          (loop
            (when (limit-reached-p)
              (return (stopped)))
            (let ((dictionary (make-dictionary problem
                                               :rows (append rows (node-branches node))
                                               :objective-p objective-p))
                  (root-p (null (node-branches node))))
              (multiple-value-bind (action a b) (run-dictionary dictionary tally)
                (ecase action
                  ((nil) (return (stopped)))
                  (:infeasible
                   (when root-p
                     (return (make-solution problem :infeasible
                                            :multipliers (dictionary-multipliers dictionary a b)))))
                  ((:optimal :unbounded)
                   ;; Only the root can be unbounded: below a bounded root
                   ;; every node is bounded, below an unbounded one there is
                   ;; no objective.
                   (when (eq action :unbounded)
                     (setf ray (dictionary-ray dictionary a b)
                           objective-p nil))
                   (let ((point (dictionary-point dictionary))
                         (bound (and objective-p (dictionary-bound dictionary))))
                     (when root-p
                       (setf root-bound bound))
                     (cond ((and incumbent (>= bound incumbent-bound)))
                           ((not (problem-integral-p problem point))
                            (destructuring-bind (first second)
                                (child-nodes problem node point bound)
                              (setf open (list* first second open))))
                           (ray
                            (return (make-solution problem :unbounded :values point :ray ray)))
                           (root-p
                            (return (make-solution problem :optimal
                                                   :values point
                                                   :duals (dictionary-duals dictionary))))
                           ((not objective-p)
                            (return (make-solution problem :optimal :values point)))
                           (t
                            (setf incumbent point
                                  incumbent-bound bound
                                  open (remove-if (lambda (waiting)
                                                    (>= (node-bound waiting) bound))
                                                  open)))))))))
            (when (null open)
              ;; proven by search: no duals, no multipliers
              (return (if incumbent
                          (make-solution problem :optimal :values incumbent)
                          (make-solution problem :infeasible))))
            (setf node (if incumbent (best-open-node open) (first open))
                  open (remove node open :test #'eq :count 1))))))))

(defmethod backend-solve ((backend simplex-backend) problem &key budget)
  "Solve PROBLEM by the exact simplex, with branch and bound when the
relaxation's answer is not an integer point. One budget step per iteration,
over all nodes, the one that proves an answer included. When BUDGET runs out
and no handler of OPTIMIZE-BUDGET-EXCEEDED allows more steps, or a limit of
BACKEND is reached, the answer is :FEASIBLE with the best integer point found
and a bound, or :BUDGET when none was found."
  (check-type budget (or null (integer 0)))
  (let ((start (get-internal-real-time))
        (rows (problem-rows problem))
        (tally (make-tally :budget budget :left budget)))
    (unwind-protect (branch-and-bound backend problem rows tally start)
      ;; also when a handler leaves the solve
      (setf (backend-statistics backend) (list :iterations (tally-iterations tally)
                                               :pivots (tally-pivots tally))
            (backend-nodes backend) (tally-nodes tally)))))

(defun simplex-backend-statistics (backend)
  "The statistics of the last call on BACKEND, a solve or an operation on the
region (BACKEND-IMPLIED-BOUNDS, BACKEND-ENTAILS-P): (:iterations n :pivots n),
summed over the nodes of a solve, or over the feasibility phase and the
optimisations of an operation. An iteration is one pass of the simplex loop,
the budget's step; a pivot is a change of basis. Both are 0 before the first
call. A fresh list."
  (check-type backend simplex-backend)
  (copy-list (backend-statistics backend)))

(defun simplex-backend-nodes (backend)
  "The relaxations the last call on BACKEND solved to an answer: for a solve
the nodes of its search, the root included, a node cut short by the budget
not counted; for an operation on the region 1 when it answered and 0 when it
was cut short. 0 before the first call."
  (check-type backend simplex-backend)
  (backend-nodes backend))

;;; Operations on the region (0.3.0): bounds and entailment of its own.
;;;
;;; An operation is one piece of work on one dictionary. The region's
;;; dictionary, with no objective, is pivoted until no basic slack is out of
;;; its range: the feasible dictionary, reached once. Each optimisation is a
;;; copy of it with an objective row written into its columns, so the minimum
;;; and the maximum both start there, and neither from where the other ended.
;;; The passes are those of RUN-DICTIONARY behind the same budget gate, under
;;; one tally for the whole operation. Finding that the dictionary is
;;; feasible is not a pass: the first pass of an optimisation is the pass a
;;; solve takes at that dictionary.
;;;
;;; The tally counts each pass once; the budget is given to each optimisation
;;; anew (0.4.0) and charged with the shared passes too. So a budget runs out
;;; exactly where it does in the protocol's default methods, which solve for
;;; each optimisation from nothing.

(defun counted-pass (dictionary tally &optional step)
  "One pass over DICTIONARY as RUN-DICTIONARY counts it, behind the budget
gate. STEP, when given, is the list of values CHOOSE-STEP returned for
DICTIONARY. The values of the step, after its pivot when it is one; NIL when
the budget ran out and no handler allowed more steps."
  (when (eql (tally-left tally) 0)
    (let ((more (signal-budget-exceeded (tally-budget tally))))
      (if more
          (setf (tally-left tally) more)
          (return-from counted-pass nil))))
  (when (tally-left tally)
    (decf (tally-left tally)))
  (incf (tally-iterations tally))
  (multiple-value-bind (action a b)
      (if step (values-list step) (choose-step dictionary))
    (when (eq action :pivot)
      (pivot dictionary a b)
      (incf (tally-pivots tally)))
    (values action a b)))

(defun reach-feasibility (dictionary tally)
  "Pivot DICTIONARY, whose objective row is zero, until no basic slack is out
of its range. :FEASIBLE, for which no pass is counted; :INFEASIBLE row tau,
after the pass that finds it; NIL when the budget ran out."
  (loop
    ;; with no objective CHOOSE-STEP says :OPTIMAL exactly when its
    ;; feasibility scan finds nothing
    (let ((step (multiple-value-list (choose-step dictionary))))
      (when (eq (first step) :optimal)
        (return :feasible))
      (multiple-value-bind (action a b) (counted-pass dictionary tally step)
        (unless (eq action :pivot)
          (return (values action a b)))))))

(defun optimise (dictionary tally)
  "Pivot DICTIONARY, which is feasible, until it answers: :OPTIMAL;
:UNBOUNDED column delta; NIL when the budget ran out."
  (loop
    (multiple-value-bind (action a b) (counted-pass dictionary tally)
      (unless (eq action :pivot)
        (return (values action a b))))))

(defun renew-budget (tally shared)
  "Give the next optimisation of an operation the budget of TALLY anew. It is
charged SHARED, the passes that reached the feasible dictionary it starts
from, which a solve of its own would take again; where they are more than the
budget it runs out as that solve would. NIL when no handler allowed enough."
  (let ((allowed (tally-budget tally)))
    (loop while (and allowed (< allowed shared))
          do (incf allowed (or (signal-budget-exceeded (tally-budget tally))
                               (return-from renew-budget nil))))
    (setf (tally-left tally) (and allowed (- allowed shared)))
    t))

(defun copy-dictionary (dictionary)
  "A dictionary PIVOT can change without changing DICTIONARY. What a pivot
never writes is shared."
  (%make-dictionary :names (dictionary-names dictionary)
                    :row-ids (dictionary-row-ids dictionary)
                    :signs (dictionary-signs dictionary)
                    :kinds (dictionary-kinds dictionary)
                    :rows (map 'simple-vector #'copy-seq (dictionary-rows dictionary))
                    :objective (copy-seq (dictionary-objective dictionary))
                    :basis (copy-seq (dictionary-basis dictionary))
                    :nonbasis (copy-seq (dictionary-nonbasis dictionary))
                    :sense (dictionary-sense dictionary)))

(defun install-objective (dictionary terms sense)
  "Make SENSE (+1 to minimise, -1 to maximise) times the sum of TERMS,
((name . coefficient) ...), the objective of DICTIONARY, written over its
nonbasic columns as they are now: a basic variable is replaced by its row.
DICTIONARY."
  (let* ((names (dictionary-names dictionary))
         (n (length names))
         (rows (dictionary-rows dictionary))
         (basis (dictionary-basis dictionary))
         (nonbasis (dictionary-nonbasis dictionary))
         (objective (make-array (1+ n) :initial-element 0)))
    (loop for (name . coefficient) in terms
          for id = (position name names)
          for weight = (* sense coefficient)
          for column = (position id nonbasis)
          do (if column
                 (incf (svref objective column) weight)
                 (let ((row (svref rows (position id basis))))
                   (dotimes (j (1+ n))
                     (incf (svref objective j) (* weight (svref row j)))))))
    (setf (dictionary-objective dictionary) objective
          (dictionary-sense dictionary) sense)
    dictionary))

(defun point-past-zero (dictionary column delta terms constant)
  "A point of the region at which the sum of TERMS plus CONSTANT is strictly
on the side of 0 towards which DICTIONARY improves it for ever, by nonbasic
COLUMN moving by DELTA: the vertex, moved along the ray by the fewest whole
steps that get there."
  (let ((point (dictionary-point dictionary))
        (ray (dictionary-ray dictionary column delta))
        ;; +1 when the sum grows along the ray, -1 when it falls
        (toward (- (dictionary-sense dictionary))))
    (flet ((along (name)
             (or (cdr (assoc name ray)) 0)))
      (let* ((at (* toward (+ constant
                              (loop for (name . coefficient) in terms
                                    sum (* coefficient (cdr (assoc name point)))))))
             ;; positive: the entering column has a cost
             (rate (* toward (loop for (name . coefficient) in terms
                                   sum (* coefficient (along name)))))
             (steps (if (plusp at) 0 (1+ (floor (- at) rate)))))
        (loop for (name . value) in point
              collect (cons name (+ value (* steps (along name)))))))))

(defun call-as-operation (backend budget function)
  "Call FUNCTION with the tally of one operation on BACKEND under BUDGET and
return its values; NIL, without calling it, when a limit of BACKEND leaves
room for no relaxation at all. The statistics and the nodes of BACKEND are
those of the operation afterwards, as after a solve."
  (let ((tally (make-tally :budget budget :left budget)))
    (unwind-protect
         ;; An operation is one relaxation and searches no tree: a limit
         ;; stops it only before its first step, and no clock is read.
         (unless (or (eql (simplex-backend-node-limit backend) 0)
                     (let ((seconds (simplex-backend-time-limit backend)))
                       (and seconds (zerop seconds))))
           (funcall function tally))
      ;; also when a handler leaves the operation
      (setf (backend-statistics backend) (list :iterations (tally-iterations tally)
                                               :pivots (tally-pivots tally))
            (backend-nodes backend) (tally-nodes tally)))))

(defmethod backend-implied-bounds ((backend simplex-backend) region expression &key budget)
  "The least and the greatest value of EXPRESSION on REGION, and :BOUNDS;
NIL, NIL, :INFEASIBLE on an empty region. Feasibility is reached once and
the minimum and the maximum are each found from that feasible dictionary.
Each of the two is given BUDGET anew, as a solve of its own would be: when it
runs out and no handler of OPTIMIZE-BUDGET-EXCEEDED allows more, or a limit
of BACKEND is 0, the answer is NIL, NIL, :BUDGET."
  (check-type budget (or null (integer 0)))
  (multiple-value-bind (terms constant) (linear-form expression)
    (multiple-value-bind (lower upper status)
        (call-as-operation
         backend budget
         (lambda (tally)
           (let ((base (make-dictionary region :objective-p nil)))
             (case (reach-feasibility base tally)
               (:infeasible
                (setf (tally-nodes tally) 1)
                (values nil nil :infeasible))
               (:feasible
                (let* ((shared (tally-iterations tally))
                       (low (install-objective (copy-dictionary base) terms 1))
                       (high (install-objective base terms -1))
                       (least (optimise low tally))
                       (greatest (and least
                                      (renew-budget tally shared)
                                      (optimise high tally))))
                  (when greatest
                    (setf (tally-nodes tally) 1)
                    (values (and (eq least :optimal)
                                 (+ constant (dictionary-bound low)))
                            (and (eq greatest :optimal)
                                 (- constant (dictionary-bound high)))
                            :bounds))))))))
      (values lower upper (or status :budget)))))

(defun entailment-from (base terms constant sides tally)
  "Whether the sum of TERMS plus CONSTANT is on the side of 0 that each of
SIDES asks for (:AT-MOST: <= 0, :AT-LEAST: >= 0) everywhere on the region of
BASE, its feasible dictionary, which is used up; TALLY has counted the passes
that reached it and no others. The three values of BACKEND-ENTAILS-P; NIL
when the budget ran out."
  (flet ((answer (entailed-p evidence)
           (setf (tally-nodes tally) 1)
           (values entailed-p evidence t)))
    (loop with proofs = '()
          with shared = (tally-iterations tally)
          for (key . more) on sides
          for first-p = t then nil
          ;; the sum is <= 0 everywhere when its maximum is, >= 0 when its
          ;; minimum is
          for sense = (if (eq key :at-most) -1 1)
          for dictionary = (install-objective (if more (copy-dictionary base) base)
                                              terms sense)
          do (multiple-value-bind (action column delta)
                 (and (or first-p (renew-budget tally shared))
                      (optimise dictionary tally))
               (ecase action
                 ((nil) (return nil))
                 (:optimal
                  (let ((extreme (+ constant (* sense (dictionary-bound dictionary)))))
                    (when (minusp (* sense extreme))
                      (return (answer nil (list :not-entailed
                                                :values (dictionary-point dictionary)))))
                    (setf proofs (append proofs
                                         (list key (dictionary-duals dictionary))))))
                 (:unbounded
                  (return (answer nil (list :not-entailed
                                            :values (point-past-zero dictionary column delta
                                                                     terms constant)))))))
          finally (return (answer t (cons :entailed proofs))))))

(defmethod backend-entails-p ((backend simplex-backend) region relation &key budget)
  "Whether RELATION holds everywhere on REGION, evidence that
CHECK-ENTAILMENT accepts, and T. One optimisation of left minus right for <=
or >=, two for =, the maximum first, from the one feasible dictionary. The
evidence is the duals of each optimisation; the Farkas multipliers of an
empty region; or a point of the region where RELATION fails, the vertex or,
when the optimisation is unbounded, a point along its ray. Each optimisation
is given BUDGET anew, as a solve of its own would be: when it runs out and
no handler of OPTIMIZE-BUDGET-EXCEEDED allows more, or a limit of BACKEND is
0, the values are NIL, NIL, NIL."
  (check-type budget (or null (integer 0)))
  (let ((sides (ecase (first relation)
                 (<= '(:at-most))
                 (>= '(:at-least))
                 (= '(:at-most :at-least)))))
    (multiple-value-bind (terms constant)
        (linear-form (list '- (second relation) (third relation)))
      (multiple-value-bind (entailed-p evidence decided-p)
          (call-as-operation
           backend budget
           (lambda (tally)
             (let ((base (make-dictionary region :objective-p nil)))
               (multiple-value-bind (state row tau) (reach-feasibility base tally)
                 (case state
                   (:infeasible
                    (setf (tally-nodes tally) 1)
                    (values t
                            (list :infeasible
                                  :multipliers (dictionary-multipliers base row tau))
                            t))
                   (:feasible
                    (entailment-from base terms constant sides tally)))))))
        (values entailed-p evidence decided-p)))))

;;; Loading the system makes the simplex the default backend, unless the
;;; caller or another backend system set one first.
(unless *optimize-backend*
  (setf *optimize-backend* (make-instance 'simplex-backend)))
