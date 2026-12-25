(in-package #:optimize-backend-simplex/tests)

;;; What an operation on the region costs (0.3.0): the statistics, the
;;; budget and the limits. The brief says that feasibility is reached once,
;;; that the minimum and the maximum are found from the same dictionary, and
;;; that the statistics cover an operation as they cover a solve. The laws
;;; below are the contract author's reading of those sentences, for the
;;; owner's review; that of the budget is the owner's since 0.4.0. They are
;;; stated in what the published backend already reports, so every expected
;;; count is computed here from ordinary solves:
;;;
;;;   F     the iterations of SOLVE on the region with no objective: the
;;;         pivots that reach a feasible dictionary, and the pass that then
;;;         finds nothing to do (0.1.0: iterations = pivots + 1);
;;;   Cmin  the iterations of SOLVE minimising the expression over the
;;;   Cmax  region, and of SOLVE maximising it. The feasibility pivots of a
;;;         solve do not depend on its objective (the smallest-index rule
;;;         reads the rows alone), so each begins with the same F - 1 pivots
;;;         and goes on from the same feasible dictionary.
;;;
;;; An operation reaches that dictionary once and runs each optimisation
;;; from it, so the pivots of the two solves are counted with the
;;; feasibility pivots once, and every optimisation ends with the one pass
;;; that answers it:
;;;
;;;   IMPLIED-BOUNDS, a region with a point    Cmin + Cmax - F + 1 iterations,
;;;                                            2 less pivots
;;;   ENTAILS-P of <= or of >=                 the iterations of its one solve
;;;                                            (Cmax of left - right for <=,
;;;                                            Cmin for >=), 1 less pivots
;;;   ENTAILS-P of =, entailed                 as IMPLIED-BOUNDS of left - right
;;;   ENTAILS-P of =, not entailed             one of the three above
;;;   either, an empty region                  F iterations, F - 1 pivots
;;;
;;; SIMPLEX-BACKEND-NODES is 1 after an operation that answered (a region is
;;; one relaxation) and 0 after one that was cut short. The budget is given
;;; to each optimisation anew and charged what its own solve takes, so an
;;; operation needs max(Cmin, Cmax) of it, not the iterations it reports.
;;; After PROJECT the statistics are those of the last question the
;;; elimination asked.

(defun operation-counts (backend)
  "(iterations pivots nodes) of the last call on BACKEND."
  (let ((statistics (simplex-backend-statistics backend)))
    (list (getf statistics :iterations)
          (getf statistics :pivots)
          (simplex-backend-nodes backend))))

(defun solve-iterations (problem)
  "The iterations of SOLVE of PROBLEM on a fresh backend."
  (let ((backend (new-backend)))
    (solve problem :backend backend)
    (getf (simplex-backend-statistics backend) :iterations)))

(defun feasibility-iterations (problem)
  "F: the iterations of a solve of the region of PROBLEM with no objective."
  (solve-iterations (problem-region problem)))

(defun optimisation-iterations (problem sense expression)
  "Cmin or Cmax: the iterations of a cold solve of EXPRESSION over the region."
  (solve-iterations (objective-problem problem sense expression)))

(defun shared-iterations (problem expression)
  "The iterations of one feasibility phase and the two optimisations of
EXPRESSION that start from it."
  (+ (optimisation-iterations problem :minimize expression)
     (optimisation-iterations problem :maximize expression)
     (- (feasibility-iterations problem))
     1))

(defun empty-region-p (problem)
  (eq (solution-status (solve (problem-region problem) :backend (new-backend)))
      :infeasible))

(defun bounds-counts (problem expression)
  "(iterations pivots nodes) that IMPLIED-BOUNDS of EXPRESSION must report."
  (if (empty-region-p problem)
      (let ((f (feasibility-iterations problem)))
        (list f (- f 1) 1))
      (let ((shared (shared-iterations problem expression)))
        (list shared (- shared 2) 1))))

(defun difference (constraint)
  "Left minus right of the relation CONSTRAINT."
  (list '- (second constraint) (third constraint)))

(defparameter *wide-expression* '(+ v0 v1 (* -2 v5)))

(defun cost-fixture (name)
  (case name
    (free (make-problem :variables '(x)))
    (optimal-12x16 (constructed-problem :optimal 3 12 16))
    (unbounded-12x16 (constructed-problem :unbounded 3 12 16))
    (infeasible-12x16 (constructed-problem :infeasible 3 12 16))
    (optimal-20x24 (constructed-problem :optimal 1 20 24))
    (t (region-fixture name))))

(defun cost-expression (expression)
  (case expression
    (wide *wide-expression*)
    (t (fixture-expression expression))))

(defun cost-constraint (constraint)
  "CONSTRAINT with the names of expressions on its left side spelled out."
  (list (first constraint) (cost-expression (second constraint)) (third constraint)))

;;; Statistics

(deftest bounds-of-its-own-and-no-projection
  ;; :BOUNDS says the backend has its own BACKEND-IMPLIED-BOUNDS and
  ;; BACKEND-ENTAILS-P; without :PROJECT the elimination is the protocol's
  (let ((capabilities (backend-capabilities (new-backend))))
    (ok (member :bounds capabilities))
    (ok (not (member :project capabilities)))
    ;; and what 0.2.0 declared is still there
    (ok (subsetp '(:linear :integer :exact :duals :certificate) capabilities))))

(deftest-parametrize bounds-cost-one-feasibility-phase-and-two-optimisations
    ((name expression)
     :rows '((thirds (+ x y))
             (thirds x)
             (thirds 7)
             (segment x)
             (segment (+ x y))
             (diamond (+ (* 2 x) y))
             (cluttered (- x y))
             (corner x)
             (wedge x)
             (wedge z)
             (free x)
             (halves n)
             (beale beale-objective)
             (chvatal chvatal-objective)
             (optimal-12x16 wide)
             (optimal-12x16 v3)
             (unbounded-12x16 wide)
             (optimal-20x24 wide)))
  (let* ((problem (cost-fixture name))
         (expression (cost-expression expression))
         (expected (shared-iterations problem expression))
         (backend (new-backend)))
    (ok (eq (nth-value 2 (implied-bounds problem expression :backend backend)) :bounds))
    (ok (equal (simplex-backend-statistics backend)
               (list :iterations expected :pivots (- expected 2))))
    (ok (eql (simplex-backend-nodes backend) 1))))

(deftest-parametrize bounds-are-cheaper-than-two-cold-solves
    ;; regions where feasibility takes real work: the two cold solves of the
    ;; default method each pay for it, the operation pays once
    ((name expression)
     :rows '((optimal-12x16 wide)
             (optimal-12x16 v3)
             (unbounded-12x16 wide)
             (optimal-20x24 wide)
             (optimal-20x24 v7)))
  (let* ((problem (cost-fixture name))
         (expression (cost-expression expression))
         (feasibility (feasibility-iterations problem))
         (cold (+ (optimisation-iterations problem :minimize expression)
                  (optimisation-iterations problem :maximize expression)))
         (backend (new-backend)))
    ;; the fixture is what it says
    (ok (>= feasibility 10))
    (implied-bounds problem expression :backend backend)
    (let ((own (getf (simplex-backend-statistics backend) :iterations)))
      (ok (< own cold))
      ;; by the pivots of one feasibility phase
      (ok (= (- cold own) (- feasibility 1))))))

(deftest-parametrize an-empty-region-costs-its-feasibility-phase
    ((name expression)
     :rows '((crossed x)
             (clash (+ x y))
             (never x)
             (infeasible-12x16 wide)))
  (let* ((problem (cost-fixture name))
         (expression (cost-expression expression))
         (feasibility (feasibility-iterations problem))
         (counts (list feasibility (- feasibility 1) 1)))
    (let ((backend (new-backend)))
      (ok (eq (nth-value 2 (implied-bounds problem expression :backend backend))
              :infeasible))
      (ok (equal (operation-counts backend) counts)))
    (dolist (relation '(<= >= =))
      (let ((backend (new-backend)))
        (ok (entails-p problem (list relation expression 0) :backend backend))
        (ok (equal (operation-counts backend) counts))))))

(deftest-parametrize a-one-sided-entailment-costs-its-solve
    ((name constraint)
     :rows '((thirds (<= (+ x y) 2/3))
             (thirds (<= (+ x y) 3/5))
             (thirds (>= (- x y) -1/2))
             (thirds (<= 0 1))
             (diamond (>= y -1))
             (wedge (<= x 100))
             (wedge (>= (+ x y) 0))
             (beale (>= beale-objective -1/20))
             (beale (<= beale-objective 1000))
             (chvatal (<= chvatal-objective 1))
             (optimal-12x16 (<= wide 0))
             (optimal-12x16 (>= wide -1000))
             (unbounded-12x16 (<= wide 0))
             (unbounded-12x16 (>= wide 0))
             (optimal-20x24 (<= wide 5))))
  (let* ((problem (cost-fixture name))
         (constraint (cost-constraint constraint))
         (solve (optimisation-iterations problem
                                         (ecase (first constraint)
                                           (<= :maximize)
                                           (>= :minimize))
                                         (difference constraint)))
         (backend (new-backend)))
    (ok (eq (nth-value 2 (entails-p problem constraint :backend backend)) t))
    (ok (equal (operation-counts backend) (list solve (- solve 1) 1)))))

(deftest-parametrize an-entailed-equality-costs-what-bounds-cost
    ((name constraint)
     :rows '((segment (= (+ x y) 3))
             (segment (= x (- 3 y)))
             (corner (= (- x y) 0))
             (thirds (= (- x x) 0))
             (halves (= m 1/2))
             (optimal-12x16 (= (- v0 v0) 0))
             (optimal-20x24 (= (- (+ v0 v1) v1 v0) 0))))
  (let* ((problem (cost-fixture name))
         (expected (shared-iterations problem (difference constraint)))
         (backend (new-backend)))
    (ok (eq (entails-p problem constraint :backend backend) t))
    (ok (equal (operation-counts backend) (list expected (- expected 2) 1)))))

(deftest-parametrize an-equality-that-fails-costs-no-more
    ;; one optimisation refutes it, or the second after the first held:
    ;; which side is tried first is the backend's business
    ((name constraint)
     :rows '((segment (= x 1))
             (segment (= (- x y) 1))
             (segment (= (- x y) -3))
             (diamond (= (+ x y) 3))
             (wedge (= (- x y) 1))
             (optimal-12x16 (= wide 0))))
  (let* ((problem (cost-fixture name))
         (constraint (cost-constraint constraint))
         (expression (difference constraint))
         (maximum (optimisation-iterations problem :maximize expression))
         (minimum (optimisation-iterations problem :minimize expression))
         (both (shared-iterations problem expression))
         (backend (new-backend)))
    (multiple-value-bind (answer evidence decided-p)
        (entails-p problem constraint :backend backend)
      (declare (ignore evidence))
      (ok (null answer))
      (ok (eq decided-p t)))
    (ok (member (operation-counts backend)
                (list (list maximum (- maximum 1) 1)
                      (list minimum (- minimum 1) 1)
                      (list both (- both 2) 1))
                :test #'equal))))

(deftest-parametrize the-kinds-play-no-part-in-the-cost
    ((seed) :rows '((401) (402) (403) (404)))
  (let* ((problem (random-integer-problem seed))
         (region (problem-region problem))
         (expression (second (region-expressions (problem-names problem)))))
    (flet ((counts (problem operation)
             (let ((backend (new-backend)))
               (funcall operation problem backend)
               (operation-counts backend))))
      (dolist (operation (list (lambda (problem backend)
                                 (implied-bounds problem expression :backend backend))
                               (lambda (problem backend)
                                 (entails-p problem (list '<= expression 0)
                                            :backend backend))))
        (ok (equal (counts problem operation) (counts region operation)))
        (ok (equal (counts problem operation) (counts problem operation)))))))

(deftest statistics-of-an-operation-keep-their-shape
  (let ((backend (new-backend)))
    (ok (equal (operation-counts backend) '(0 0 0)))
    (implied-bounds (region-thirds-problem) '(+ x y) :backend backend)
    (let ((statistics (simplex-backend-statistics backend)))
      (ok (= (length statistics) 4))
      (ok (counter-p (getf statistics :iterations)))
      (ok (counter-p (getf statistics :pivots))))
    (entails-p (region-thirds-problem) '(<= (+ x y) 2/3) :backend backend)
    (let ((statistics (simplex-backend-statistics backend)))
      (ok (= (length statistics) 4))
      (ok (counter-p (getf statistics :iterations)))
      (ok (counter-p (getf statistics :pivots))))))

(deftest statistics-are-of-the-last-call
  (let ((backend (new-backend))
        (wide (cost-fixture 'optimal-12x16))
        (thirds (region-thirds-problem)))
    (flet ((fresh (thunk)
             (let ((backend (new-backend)))
               (funcall thunk backend)
               (operation-counts backend))))
      (let ((solve (lambda (backend) (solve wide :backend backend)))
            (wide-bounds (lambda (backend)
                           (implied-bounds wide *wide-expression* :backend backend)))
            (bounds (lambda (backend) (implied-bounds thirds '(+ x y) :backend backend)))
            (entailment (lambda (backend)
                          (entails-p thirds '(<= (+ x y) 2/3) :backend backend))))
        ;; the four differ, so one cannot pass for another
        (ok (= (length (remove-duplicates (mapcar #'fresh (list solve wide-bounds bounds
                                                                 entailment))
                                          :test #'equal))
               4))
        (dolist (thunk (list solve bounds wide-bounds entailment solve entailment bounds))
          (funcall thunk backend)
          (ok (equal (operation-counts backend) (fresh thunk))))))))

(deftest statistics-when-a-handler-leaves-the-operation
  ;; as for a solve: the steps that were taken are reported, and nothing was
  ;; answered
  (let ((problem (cost-fixture 'optimal-12x16)))
    (flet ((left (thunk)
             (let ((backend (new-backend)))
               (list (handler-case (progn (funcall thunk backend) :returned)
                       (optimize-budget-exceeded () :left))
                     (getf (simplex-backend-statistics backend) :iterations)
                     (simplex-backend-nodes backend)))))
      (ok (equal (left (lambda (backend)
                         (solve (objective-problem problem :minimize *wide-expression*)
                                :backend backend :budget 3)))
                 '(:left 3 0)))
      (ok (equal (left (lambda (backend)
                         (implied-bounds problem *wide-expression*
                                         :backend backend :budget 3)))
                 '(:left 3 0)))
      (ok (equal (left (lambda (backend)
                         (entails-p problem (list '<= *wide-expression* 0)
                                    :backend backend :budget 3)))
                 '(:left 3 0)))
      ;; in the second optimisation of an operation too: the maximum, one
      ;; step short of what its solve needs, which is enough for the minimum
      (let ((least (optimisation-iterations problem :minimize *wide-expression*))
            (greatest (optimisation-iterations problem :maximize *wide-expression*)))
        (ok (< least greatest))
        (ok (equal (left (lambda (backend)
                           (implied-bounds problem *wide-expression*
                                           :backend backend :budget (1- greatest))))
                   (list :left (1- (shared-iterations problem *wide-expression*)) 0)))))))

;;; Budget: each optimisation is given the budget anew (0.4.0, the owner's
;;; decision of 2026-12-25). It is charged the iterations a solve of its own
;;; would take, the feasibility pivots included although they were made once,
;;; so an operation needs the budget its dearest solve needs, as through the
;;; protocol's default methods.

(defun solve-costs (kind name argument)
  "The iterations of each solve by which the protocol's default method
answers the budget case KIND NAME ARGUMENT, in order."
  (let ((backend (make-instance 'itemised-backend)))
    (funcall (budget-case-operation kind name argument) backend nil)
    (reverse (solve-items backend))))

(defun region-operation (kind problem argument)
  "A function of a backend and a budget that runs the operation KIND on
PROBLEM with ARGUMENT and returns its values as a list."
  (ecase kind
    (:bounds (lambda (backend budget)
               (multiple-value-list
                (implied-bounds problem argument :backend backend :budget budget))))
    (:entails (lambda (backend budget)
                (multiple-value-list
                 (entails-p problem argument :backend backend :budget budget))))))

(defun out-of-budget (kind)
  (ecase kind
    (:bounds '(nil nil :budget))
    (:entails '(nil nil nil))))

(defun operation-budget-run (operation budget allowance)
  "OPERATION on a fresh backend under BUDGET; each time it runs out
ALLOWANCE more steps are allowed, or none when ALLOWANCE is NIL. Three
values: the values of the operation as a list, the budgets the condition
reported, in order, and the backend."
  (let ((backend (new-backend))
        (reported '()))
    (values (handler-bind ((optimize-budget-exceeded
                             (lambda (condition)
                               (push (optimize-budget-exceeded-budget condition) reported)
                               (when allowance
                                 (store-value allowance condition)))))
              (funcall operation backend budget))
            (reverse reported)
            backend)))

(defparameter *budget-cases*
  '((:bounds thirds (+ x y))
    (:bounds thirds 7)
    (:bounds free x)
    (:bounds wedge x)
    (:bounds segment (+ x y))
    (:bounds crossed x)
    (:bounds beale beale-objective)
    (:bounds chvatal chvatal-objective)
    (:bounds optimal-12x16 wide)
    (:bounds unbounded-12x16 wide)
    (:bounds infeasible-12x16 wide)
    (:entails thirds (<= (+ x y) 2/3))
    (:entails thirds (<= (+ x y) 3/5))
    (:entails wedge (<= x 100))
    (:entails segment (= (+ x y) 3))
    (:entails segment (= x 1))
    (:entails crossed (<= x 0))
    (:entails beale (>= beale-objective -1/20))
    (:entails optimal-12x16 (<= wide 0))
    (:entails optimal-12x16 (= (- v0 v0) 0))
    (:entails unbounded-12x16 (>= wide 0))))

(defun budget-case-operation (kind name argument)
  (region-operation kind (cost-fixture name)
                    (ecase kind
                      (:bounds (cost-expression argument))
                      (:entails (cost-constraint argument)))))

(deftest-parametrize an-operation-gives-each-optimisation-the-budget
    ((kind name argument) :rows *budget-cases*)
  (let* ((operation (budget-case-operation kind name argument))
         (out-of-budget (out-of-budget kind))
         (costs (solve-costs kind name argument))
         (needed (reduce #'max costs)))
    (multiple-value-bind (unlimited reported backend)
        (operation-budget-run operation nil nil)
      (let* ((counts (operation-counts backend))
             (iterations (first counts)))
        (ok (null reported))
        (ok (>= iterations 1))
        (ok (not (equal unlimited out-of-budget)))
        ;; what the dearest solve needs is enough
        (multiple-value-bind (answer reported backend)
            (operation-budget-run operation needed nil)
          (ok (equal answer unlimited))
          (ok (null reported))
          (ok (equal (operation-counts backend) counts)))
        ;; one below runs out, once, with the caller's budget, and every
        ;; step of it was taken: in the second optimisation those after the
        ;; feasible dictionary, on top of the whole first one
        (multiple-value-bind (answer reported backend)
            (operation-budget-run operation (1- needed) nil)
          (ok (equal answer out-of-budget))
          (ok (equal reported (list (1- needed))))
          (ok (eql (first (operation-counts backend))
                   (if (= (first costs) needed)
                       (1- needed)
                       (- (+ (first costs) needed)
                          (feasibility-iterations (cost-fixture name))))))
          (ok (eql (third (operation-counts backend)) 0)))
        ;; allowed one step at a time it runs out once per iteration of
        ;; each solve, and goes on in place: the same answer, evidence
        ;; included, and the same totals
        (multiple-value-bind (answer reported backend)
            (operation-budget-run operation 0 1)
          (ok (equal answer unlimited))
          (ok (= (length reported) (reduce #'+ costs)))
          (ok (every #'zerop reported))
          (ok (equal (operation-counts backend) counts)))
        ;; STORE-VALUE from one below: what it allows is for the
        ;; optimisation that ran out
        (multiple-value-bind (answer reported backend)
            (operation-budget-run operation (1- needed) 1)
          (ok (equal answer unlimited))
          (ok (equal reported (make-list (count needed costs)
                                         :initial-element (1- needed))))
          (ok (equal (operation-counts backend) counts)))))))

(deftest-parametrize an-operation-without-budget-runs-out
    ((kind name argument) :rows *budget-cases*)
  (multiple-value-bind (answer reported backend)
      (operation-budget-run (budget-case-operation kind name argument) 0 nil)
    (ok (equal answer (out-of-budget kind)))
    (ok (equal reported '(0)))
    (ok (equal (operation-counts backend) '(0 0 0)))))

(deftest-parametrize the-budget-is-given-to-each-optimisation-anew
    ;; as the default method gives it to each of its solves: the larger of
    ;; the two is enough, though the operation takes more iterations.
    ((name expression)
     :rows '((beale beale-objective)
             (chvatal chvatal-objective)
             (optimal-12x16 wide)
             (optimal-20x24 wide)))
  (let* ((problem (cost-fixture name))
         (expression (cost-expression expression))
         (larger (max (optimisation-iterations problem :minimize expression)
                      (optimisation-iterations problem :maximize expression)))
         (operation (region-operation :bounds problem expression)))
    (ok (< larger (shared-iterations problem expression)))
    (multiple-value-bind (answer reported) (operation-budget-run operation larger nil)
      (ok (equal answer (operation-budget-run operation nil nil)))
      (ok (null reported)))
    (multiple-value-bind (answer reported) (operation-budget-run operation (1- larger) nil)
      (ok (equal answer '(nil nil :budget)))
      (ok (equal reported (list (1- larger)))))))

;;; The limits of 0.2.0: an operation is one node

(deftest-parametrize a-limit-of-zero-answers-without-a-step
    ((initarg) :rows '((:node-limit) (:time-limit)))
  (let ((signalled 0))
    (handler-bind ((optimize-budget-exceeded (lambda (condition)
                                               (declare (ignore condition))
                                               (incf signalled))))
      (let ((backend (make-instance 'simplex-backend initarg 0)))
        (ok (equal (multiple-value-list
                    (implied-bounds (region-thirds-problem) '(+ x y) :backend backend))
                   '(nil nil :budget)))
        (ok (equal (operation-counts backend) '(0 0 0))))
      (let ((backend (make-instance 'simplex-backend initarg 0)))
        (ok (equal (multiple-value-list
                    (entails-p (region-thirds-problem) '(<= (+ x y) 2/3) :backend backend))
                   '(nil nil nil)))
        (ok (equal (operation-counts backend) '(0 0 0))))
      (let ((backend (make-instance 'simplex-backend initarg 0)))
        (ok (eq (nth-value 1 (project (region-thirds-problem) '(x) :backend backend))
                :budget))
        (ok (equal (operation-counts backend) '(0 0 0)))))
    (ok (zerop signalled))))

(deftest limits-that-leave-room-change-nothing
  (dolist (backend (list (make-instance 'simplex-backend :node-limit 1)
                         (make-instance 'simplex-backend :time-limit 3600)))
    (ok (equal (multiple-value-list
                (implied-bounds (region-thirds-problem) '(+ x y) :backend backend))
               '(0 2/3 :bounds)))
    (ok (equal (operation-counts backend)
               (bounds-counts (region-thirds-problem) '(+ x y))))
    (ok (eq (entails-p (segment-problem) '(= (+ x y) 3) :backend backend) t))
    (ok (eql (simplex-backend-nodes backend) 1))
    (ok (equal (projection-of (diamond-problem) '(y) backend)
               '((:problem :variables ((y :lower -1 :upper 3)) :constraints ()
                  :objective nil)
                 :projected)))))

;;; PROJECT: the protocol's elimination asks this backend, question by
;;; question

(defclass recording-backend (simplex-backend)
  ((questions :initform '()
              :accessor recorded-questions
              :documentation "Newest first: ((iterations pivots nodes) region
expression budget) of every question about bounds the backend was asked."))
  (:documentation "A SIMPLEX-BACKEND that records what each question about
bounds cost it. Its methods are those of SIMPLEX-BACKEND."))

(defmethod backend-implied-bounds :around ((backend recording-backend) region expression
                                           &key budget)
  (multiple-value-prog1 (call-next-method)
    (push (list (operation-counts backend) region expression budget)
          (recorded-questions backend))))

(defun recorded-iterations (backend)
  (reduce #'+ (recorded-questions backend) :key #'caar))

(defclass cold-backend ()
  ((inner :initform (make-instance 'simplex-backend) :reader cold-inner)
   (iterations :initform 0 :accessor cold-iterations))
  (:documentation "The same simplex behind the protocol's default methods:
it has BACKEND-SOLVE and nothing else, and adds up the iterations of its
solves. What a projection costs at two cold solves a question."))

(defmethod backend-capabilities ((backend cold-backend))
  '(:linear :exact :duals :certificate))

(defmethod backend-solve ((backend cold-backend) problem &key budget)
  (let ((inner (cold-inner backend)))
    (multiple-value-prog1 (backend-solve inner problem :budget budget)
      (incf (cold-iterations backend)
            (getf (simplex-backend-statistics inner) :iterations)))))

(defclass itemised-backend (cold-backend)
  ((items :initform '() :accessor solve-items
          :documentation "The iterations of each solve, newest first."))
  (:documentation "A COLD-BACKEND that keeps the cost of each of its solves."))

(defmethod backend-solve :after ((backend itemised-backend) problem &key budget)
  (declare (ignore problem budget))
  (push (getf (simplex-backend-statistics (cold-inner backend)) :iterations)
        (solve-items backend)))

(defun dense-problem (variables constraints box)
  "VARIABLES variables V0, V1, ... in [-BOX, BOX] and CONSTRAINTS rows that
each mention all of them: the family of the protocol's own cost tests."
  (let ((names (loop for i below variables collect (numbered-symbol "V" i))))
    (make-problem
     :variables (loop for name in names
                      collect (list name :lower (- box) :upper box))
     :constraints
     (loop for r below constraints
           collect (list '<=
                         (cons '+ (loop for name in names
                                        for v from 0
                                        for c = (- (mod (+ (* r 7) (* v 13) (* r v) 3) 11) 5)
                                        collect (list '* (if (zerop c) 1 c) name)))
                         (+ 5 (mod (* r 3) 20)))))))

(deftest-parametrize every-question-of-a-projection-costs-what-bounds-cost
    ((name variables)
     :rows '((thirds (x))
             (thirds (x y))
             (segment (x))
             (diamond (y))
             (cluttered (x))
             (wedge (x z))
             (halves (n b))
             (crossed (x))
             (dense-4x4 (v0 v1))
             (dense-5x5 (v0 v1))))
  (let ((problem (case name
                   (dense-4x4 (dense-problem 4 4 10))
                   (dense-5x5 (dense-problem 5 5 10))
                   (t (region-fixture name))))
        (backend (make-instance 'recording-backend)))
    (ok (equal (projection-of problem variables backend)
               (projection-of problem variables (reference))))
    ;; the elimination is the protocol's: it asked this backend
    (ok (plusp (length (recorded-questions backend))))
    (ok (every (lambda (question)
                 (destructuring-bind (counts region expression budget) question
                   (and (null budget)
                        (equal counts (bounds-counts region expression)))))
               (recorded-questions backend)))
    ;; and the statistics are those of the last question
    (ok (equal (operation-counts backend)
               (first (first (recorded-questions backend)))))))

(deftest-parametrize a-dense-projection-stays-small
    ;; QUESTIONS are the protocol's own limits for these problems (its
    ;; tests/region-cost.lisp); the elimination of 0.6.0 asks 48, 77 and 193.
    ;; ITERATIONS: the law gives 401, 775 and 2474 (measured with the
    ;; contract's prototype), with room left for another order of questions.
    ;; On this family that is also what two cold solves a question take: the
    ;; origin is a point of every system the elimination asks about, so F is
    ;; 1 and there is no feasibility phase to share.
    ((variables constraints questions iterations)
     :rows '((6 6 80 450)
             (7 7 150 850)
             (8 8 300 2700)))
  (let ((problem (dense-problem variables constraints 10))
        (own (make-instance 'recording-backend))
        (cold (make-instance 'cold-backend))
        (box (list :problem
                   :variables '((v0 :lower -10 :upper 10) (v1 :lower -10 :upper 10))
                   :constraints '() :objective nil)))
    (ok (equal (projection-of problem '(v0 v1) own) (list box :projected)))
    (ok (equal (projection-of problem '(v0 v1) cold) (list box :projected)))
    (ok (<= (length (recorded-questions own)) questions))
    (ok (<= (recorded-iterations own) iterations))
    (ok (<= (recorded-iterations own) (cold-iterations cold)))))

(deftest-parametrize a-projection-is-cheaper-than-two-cold-solves-a-question
    ;; regions whose feasibility takes pivots: every question the
    ;; elimination asks about a system with a point saves them once. Onto all
    ;; its variables a problem is not eliminated at all: the questions are
    ;; which rows are needed and which are equalities.
    ((seed variables constraints kept)
     :rows '((1 7 7 (v0 v1))
             (3 6 8 (v0 v1))
             (3 12 16 :all)))
  (let* ((problem (constructed-problem :optimal seed variables constraints))
         (kept (if (eq kept :all) (problem-names problem) kept))
         (own (make-instance 'recording-backend))
         (cold (make-instance 'cold-backend)))
    (let ((projection (projection-of problem kept own)))
      (ok (eq (second projection) :projected))
      (ok (equal projection (projection-of problem kept cold))))
    (ok (< (recorded-iterations own) (cold-iterations cold)))))

(deftest a-projection-gives-each-question-the-budget
  ;; the budget of PROJECT bounds each optimisation of each question
  ;; separately (and the rows the elimination makes by pairing: none here,
  ;; every variable is kept). With what the dearest solve needs every
  ;; question is answered; with one less its question runs out, once, and
  ;; the projection with it.
  (let* ((problem (cost-fixture 'optimal-12x16))
         (kept (problem-names problem))
         (unlimited (make-instance 'recording-backend))
         (projection (projection-of problem kept unlimited))
         (dearest (loop for (nil region expression) in (recorded-questions unlimited)
                        maximize (optimisation-iterations region :minimize expression)
                        maximize (optimisation-iterations region :maximize expression))))
    (ok (eq (second projection) :projected))
    ;; the fixture is what it says: some question is two optimisations that
    ;; together take more than the budget
    (ok (< dearest (reduce #'max (recorded-questions unlimited) :key #'caar)))
    (flet ((run (budget)
             (let ((backend (make-instance 'recording-backend))
                   (reported '()))
               (handler-bind ((optimize-budget-exceeded
                                (lambda (condition)
                                  (push (optimize-budget-exceeded-budget condition)
                                        reported))))
                 (multiple-value-bind (result status)
                     (project problem kept :backend backend :budget budget)
                   (list (and result (problem-form result)) status reported
                         (every (lambda (question) (eql (fourth question) budget))
                                (recorded-questions backend))))))))
      (ok (equal (run dearest) (append projection (list '() t))))
      (ok (equal (run (1- dearest)) (list nil :budget (list (1- dearest)) t))))))
