(in-package #:optimize-backend-simplex)

;;; optimize-backend-simplex 0.1.0: an exact rational simplex on a condensed
;;; dictionary.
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

(defclass simplex-backend ()
  ((statistics :initform (list :iterations 0 :pivots 0)
               :type list
               :accessor backend-statistics
               :documentation "(:iterations n :pivots n) of the last solve.")
   (nodes :initform 0
          :type (integer 0)
          :accessor backend-nodes
          :documentation "The relaxations solved by the last solve.")
   (node-limit :initarg :node-limit
               :initform nil
               :reader simplex-backend-node-limit
               :documentation "NIL, or the most relaxations one solve may solve.")
   (time-limit :initarg :time-limit
               :initform nil
               :reader simplex-backend-time-limit
               :documentation "NIL, or the seconds one solve may take."))
  (:documentation "Exact rational simplex for linear problems: no floats, no
tolerance. Terminates on degenerate problems; returns duals and a
certificate with every :OPTIMAL answer, Farkas multipliers with every
:INFEASIBLE one, a point and a ray with every :UNBOUNDED one. One budget
step per simplex iteration."))

(defmethod backend-capabilities ((backend simplex-backend))
  (list :linear :exact :duals :certificate))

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

(defun make-dictionary (problem)
  "The starting dictionary of PROBLEM: the slacks basic, the variables
nonbasic at 0."
  (let* ((names (map 'simple-vector #'variable-name (problem-variables problem)))
         (n (length names))
         (index (make-hash-table :test #'eq :size (max 1 n)))
         (protocol-rows (problem-rows problem))
         (m (length protocol-rows))
         (row-ids (make-array m))
         (signs (make-array m))
         (kinds (make-array (+ n m) :initial-element :free))
         (rows (make-array m))
         (basis (make-array m))
         (nonbasis (make-array n))
         (objective (make-array (1+ n) :initial-element 0)))
    (dotimes (j n)
      (setf (gethash (svref names j) index) j
            (svref nonbasis j) j))
    (loop for (id relation terms rhs) in protocol-rows
          for i from 0
          for sign = (if (eq relation '<=) -1 1)
          for row = (make-array (1+ n) :initial-element 0)
          do (loop for (name . coefficient) in terms
                   do (incf (svref row (gethash name index)) (* sign coefficient)))
             (setf (svref row n) (- (* sign rhs))
                   (svref row-ids i) id
                   (svref signs i) sign
                   (svref kinds (+ n i)) (if (eq relation '=) :fixed :nonneg)
                   (svref rows i) row
                   (svref basis i) (+ n i)))
    (multiple-value-bind (sense terms) (problem-objective-terms problem)
      (let ((sigma (if (eq sense :maximize) -1 1)))
        (loop for (name . coefficient) in terms
              do (incf (svref objective (gethash name index)) (* sigma coefficient)))
        (%make-dictionary :names names :row-ids row-ids :signs signs :kinds kinds
                          :rows rows :objective objective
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

(defmethod backend-solve ((backend simplex-backend) problem &key budget)
  "Solve PROBLEM by the exact simplex. One budget step per iteration, the
one that proves the answer included; when BUDGET runs out and no handler of
OPTIMIZE-BUDGET-EXCEEDED allows more steps, the answer is a :BUDGET solution."
  (check-type budget (or null (integer 0)))
  (let ((dictionary (make-dictionary problem))
        (left budget)
        (iterations 0)
        (pivots 0))
    (declare (type (integer 0) iterations pivots))
    (unwind-protect
         (loop
           ;; The budget is a gate in front of the pass: it never changes
           ;; what the pass does.
           (when (eql left 0)
             (let ((more (signal-budget-exceeded budget)))
               (if more
                   (setf left more)
                   (return (make-solution problem :budget)))))
           (when left
             (decf left))
           (incf iterations)
           (multiple-value-bind (action a b) (choose-step dictionary)
             (ecase action
               (:pivot
                (pivot dictionary a b)
                (incf pivots))
               (:optimal
                (return (make-solution problem :optimal
                                       :values (dictionary-point dictionary)
                                       :duals (dictionary-duals dictionary))))
               (:infeasible
                (return (make-solution problem :infeasible
                                       :multipliers (dictionary-multipliers dictionary a b))))
               (:unbounded
                (return (make-solution problem :unbounded
                                       :values (dictionary-point dictionary)
                                       :ray (dictionary-ray dictionary a b)))))))
      ;; also when a handler leaves the solve
      (setf (backend-statistics backend)
            (list :iterations iterations :pivots pivots)))))

(defun simplex-backend-statistics (backend)
  "The statistics of the last solve on BACKEND: (:iterations n :pivots n).
An iteration is one pass of the simplex loop, the budget's step; a pivot is
a change of basis. Both are 0 before the first solve. A fresh list."
  (check-type backend simplex-backend)
  (copy-list (backend-statistics backend)))

(defun simplex-backend-nodes (backend)
  "The relaxations the last solve on BACKEND solved to an answer: the nodes
of its search, the root included. 0 before the first solve.

0.2.0 contract stub: nothing counts the nodes yet."
  (check-type backend simplex-backend)
  (backend-nodes backend))

;;; Loading the system makes the simplex the default backend, unless the
;;; caller or another backend system set one first.
(unless *optimize-backend*
  (setf *optimize-backend* (make-instance 'simplex-backend)))
