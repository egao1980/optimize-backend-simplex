(in-package #:optimize-backend-simplex/tests)

;;; 0.2.0, branch and bound: fixtures. Problems with integer variables whose
;;; optimum is known without the backend: by hand, by enumeration, by dynamic
;;; programming or over permutations. Everything here uses the exports of
;;; optimize-protocol only.

(defvar *sink* nil
  "Where a form under SIGNALS puts its value, so the compiler keeps the call.")

(defun objective-at (problem values)
  "The single objective of PROBLEM at VALUES, its constant included; NIL
without an objective."
  (multiple-value-bind (sense terms constant) (problem-objective-terms problem)
    (and sense
         (+ constant
            (loop for (name . coefficient) in terms
                  sum (* coefficient (cdr (assoc name values))))))))

(defun better-p (problem a b)
  "True when objective A is strictly better than B in PROBLEM's sense."
  (if (eq (problem-objective-terms problem) :maximize)
      (> a b)
      (< a b)))

(defun brute-force-optimum (problem)
  "PROBLEM by enumeration: every variable must be an integer variable bounded
both ways, and there is one objective. Two values: the optimal objective and
a point that has it; NIL and NIL when no integer point satisfies the rows."
  (let ((best nil)
        (best-point nil))
    (labels ((walk (variables point)
               (if (null variables)
                   (let ((values (reverse point)))
                     (when (problem-satisfied-p problem values)
                       (let ((objective (objective-at problem values)))
                         (when (or (null best) (better-p problem objective best))
                           (setf best objective
                                 best-point values)))))
                   (let ((variable (first variables)))
                     (loop for k from (ceiling (variable-lower variable))
                             to (floor (variable-upper variable))
                           do (walk (rest variables)
                                    (acons (variable-name variable) k point)))))))
      (walk (problem-variables problem) '()))
    (values best best-point)))

;;; Knapsacks: maximise the value of the items taken within a capacity.

(defun knapsack-data (seed items)
  "Three values for the knapsack that SEED names: the values and the weights
of ITEMS items (a weight in [5, 34], a value of the weight plus [0, 11]) and
the capacity, half the total weight."
  (let* ((pick (make-generator seed))
         (weights (loop repeat items collect (+ 5 (funcall pick 30))))
         (values (loop for weight in weights collect (+ weight (funcall pick 12)))))
    (values values weights (floor (reduce #'+ weights) 2))))

(defun knapsack-problem (values weights capacity)
  "Booleans I0, I1, ...; the row WEIGHT; maximise the value taken."
  (let ((names (loop for i below (length values) collect (numbered-symbol "I" i))))
    (make-problem
     :variables (loop for name in names collect (list name :kind :boolean))
     :constraints (list (list :constraint 'weight
                              (list '<= (sum-form weights names) capacity)))
     :objective (list :maximize (sum-form values names)))))

(defun knapsack-optimum (values weights capacity)
  "The best value within CAPACITY, by dynamic programming over capacities."
  (let ((best (make-array (1+ capacity) :initial-element 0)))
    (loop for value in values
          for weight in weights
          do (loop for c from capacity downto weight
                   do (setf (aref best c)
                            (max (aref best c) (+ value (aref best (- c weight)))))))
    (aref best capacity)))

(defun seeded-knapsack (seed items)
  "Two values: the knapsack problem that SEED names and its optimum."
  (multiple-value-bind (values weights capacity) (knapsack-data seed items)
    (values (knapsack-problem values weights capacity)
            (knapsack-optimum values weights capacity))))

;;; Assignments: one task per worker and one worker per task, least cost.

(defun assignment-names (size)
  "A list of rows of names: X-i-j is 1 when worker i takes task j."
  (loop for i below size
        collect (loop for j below size
                      collect (intern (format nil "X-~D-~D" i j)
                                      '#:optimize-backend-simplex/tests))))

(defun assignment-problem (costs &optional loads limit)
  "The assignment problem of COSTS, a list of rows. With LOADS (rows as
COSTS) and LIMIT, the row LOAD as well: the total load of the pairs chosen
is at most LIMIT."
  (let* ((size (length costs))
         (names (assignment-names size))
         (flat (apply #'append names))
         (ones (make-list size :initial-element 1)))
    (make-problem
     :variables (loop for name in flat collect (list name :kind :boolean))
     :constraints
     (append (loop for row in names
                   collect (list '= (sum-form ones row) 1))
             (loop for j below size
                   collect (list '= (sum-form ones (mapcar (lambda (row) (nth j row)) names)) 1))
             (when loads
               (list (list :constraint 'load
                           (list '<= (sum-form (apply #'append loads) flat) limit)))))
     :objective (list :minimize (sum-form (apply #'append costs) flat)))))

(defun assignment-optimum (costs &optional loads limit)
  "The least cost over every permutation (within LIMIT of LOADS, when
given); NIL when no permutation is within the limit."
  (let ((size (length costs))
        (best nil))
    (labels ((walk (i used cost load)
               (if (= i size)
                   (when (and (or (null loads) (<= load limit))
                              (or (null best) (< cost best)))
                     (setf best cost))
                   (dotimes (j size)
                     (unless (member j used)
                       (walk (1+ i) (cons j used)
                             (+ cost (nth j (nth i costs)))
                             (if loads (+ load (nth j (nth i loads))) 0)))))))
      (walk 0 '() 0 0))
    best))

(defun seeded-table (seed size limit)
  "SIZE rows of SIZE numbers in [1, LIMIT], named by SEED."
  (let ((pick (make-generator seed)))
    (loop repeat size
          collect (loop repeat size collect (1+ (funcall pick limit))))))

;;; Set covers: the cheapest sets that together hold every element.

(defun cover-problem (sets weights)
  "SETS is a list of lists of elements (integers from 0); set i is the
Boolean S<i> and costs the i-th of WEIGHTS. One row per element, named by
its number: the sets that hold it sum to at least 1. Minimise the cost."
  (let ((names (loop for i below (length sets) collect (numbered-symbol "S" i)))
        (elements (sort (remove-duplicates (apply #'append sets)) #'<)))
    (make-problem
     :variables (loop for name in names collect (list name :kind :boolean))
     :constraints (loop for element in elements
                        collect (list '>=
                                      (cons '+ (loop for set in sets
                                                     for name in names
                                                     when (member element set)
                                                       collect name))
                                      1))
     :objective (list :minimize (sum-form weights names)))))

;;; What holds for every answer with values to a problem with integer
;;; variables and one objective or none.

(defun expect-integer-point (problem solution)
  "SOLUTION is :OPTIMAL or :FEASIBLE with an exact, feasible and integral
point, and the certificate it carries holds."
  (let ((values (solution-values solution))
        (certificate (solution-certificate solution)))
    (ok (member (solution-status solution) '(:optimal :feasible)))
    (ok (solution-exact-p solution))
    (ok (every #'rationalp (mapcar #'cdr values)))
    (ok (feasible-point-p problem values))
    (ok (eq t (problem-integral-p problem values)))
    (ok (eql (solution-objective solution) (objective-at problem values)))
    (ok (consp certificate))
    (ok (eq t (check-certificate problem certificate)))
    (ok (eq t (check-certificate problem (list :feasible :values values))))))

(defun expect-found-by-search (problem solution objective)
  "SOLUTION is the optimum OBJECTIVE of PROBLEM proven by search: the
:FEASIBLE certificate, no duals, and the bound is the objective."
  (ok (eq (solution-status solution) :optimal))
  (ok (eql (solution-objective solution) objective))
  (expect-integer-point problem solution)
  (ok (equal (solution-certificate solution)
             (list :feasible :values (solution-values solution))))
  (ok (null (solution-duals solution)))
  (ok (eql (solution-bound solution) objective))
  (ok (eql (solution-gap solution) 0)))

(defun expect-found-at-the-root (problem solution objective)
  "SOLUTION is the optimum OBJECTIVE of PROBLEM and the relaxation's own:
the :OPTIMAL certificate with its duals."
  (let ((certificate (solution-certificate solution)))
    (ok (eq (solution-status solution) :optimal))
    (ok (eql (solution-objective solution) objective))
    (expect-integer-point problem solution)
    (ok (eq (first certificate) :optimal))
    (ok (equal (getf (rest certificate) :values) (solution-values solution)))
    (ok (equal (getf (rest certificate) :duals) (solution-duals solution)))
    (ok (eql (solution-bound solution) objective))))

(defun solve-fresh (problem &rest initargs)
  "Two values: PROBLEM's answer on a fresh backend made with INITARGS, and
that backend."
  (let ((backend (apply #'make-instance 'simplex-backend initargs)))
    (values (solve problem :backend backend) backend)))
