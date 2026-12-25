(in-package #:optimize-backend-simplex/tests)

;;; 0.4.0: a budget means the same through this backend's own methods and
;;; through the protocol's default methods. COLD-BACKEND is the same simplex
;;; behind the default methods, one solve from nothing for each optimisation.
;;; Under every budget, and every handler that allows more steps, both give
;;; the same answer after the same conditions.

(defun budget-run-on (backend operation budget allowance)
  "The values of OPERATION on BACKEND under BUDGET, as a list, and the
budgets reported, in order. Each time it runs out ALLOWANCE more steps are
allowed, or none when ALLOWANCE is NIL."
  (let ((reported '()))
    (values (handler-bind ((optimize-budget-exceeded
                             (lambda (condition)
                               (push (optimize-budget-exceeded-budget condition) reported)
                               (when allowance
                                 (store-value allowance condition)))))
              (funcall operation backend budget))
            (reverse reported))))

(defun without-evidence (kind answer)
  "ANSWER, the values of an operation, without the evidence of an entailment:
its multipliers are in another order than the default method's."
  (if (eq kind :entails)
      (list (first answer) (third answer))
      answer))

(defun expect-same-under-budgets (kind operation budgets &optional problem constraint)
  "OPERATION does under each of BUDGETS on a SIMPLEX-BACKEND what it does on a
COLD-BACKEND. The evidence of an entailment of CONSTRAINT by PROBLEM is
checked."
  (let ((differences '()))
    (dolist (budget budgets)
      (dolist (allowance '(nil 1 3 1000))
        (multiple-value-bind (answer reported)
            (budget-run-on (new-backend) operation budget allowance)
          (multiple-value-bind (expected expected-reported)
              (budget-run-on (make-instance 'cold-backend) operation budget allowance)
            (unless (and (equal (without-evidence kind answer)
                                (without-evidence kind expected))
                         (equal reported expected-reported)
                         (or (not (eq kind :entails))
                             (not (third answer))
                             (check-entailment problem constraint (second answer))))
              (push (list budget allowance answer reported expected expected-reported)
                    differences))))))
    (ok (null differences))))

(deftest-parametrize every-budget-answers-as-through-the-default-methods
    ((kind name argument) :rows *budget-cases*)
  (expect-same-under-budgets
   kind (budget-case-operation kind name argument)
   (loop for budget from 0 to (1+ (reduce #'max (solve-costs kind name argument)))
         collect budget)
   (cost-fixture name) (and (eq kind :entails) (cost-constraint argument))))

(deftest-parametrize generated-regions-under-every-budget
    ((seed) :rows (loop for seed from 201 to 212 collect (list seed)))
  (let* ((problem (random-problem seed :variables 4 :constraints 5))
         (names (problem-names problem))
         (expression (list '+ (first names) (second names)))
         (constraint (list '= expression 0))
         (budgets (loop for budget from 0 to 12 collect budget)))
    (expect-same-under-budgets :bounds (region-operation :bounds problem expression) budgets)
    (expect-same-under-budgets :entails (region-operation :entails problem constraint) budgets
                               problem constraint)))

(deftest-parametrize a-projection-under-every-budget
    ((name variables)
     :rows '((thirds (x))
             (segment (x))
             (cluttered (x))
             (halves (n b))
             (crossed (x))
             (dense-3x3 (v0 v1))))
  (let ((problem (if (eq name 'dense-3x3) (dense-problem 3 3 10) (region-fixture name))))
    (expect-same-under-budgets
     :project
     (lambda (backend budget)
       (multiple-value-bind (result status)
           (project problem variables :backend backend :budget budget)
         (list (and result (problem-form result)) status)))
     (loop for budget from 0 to 16 collect budget))))

(deftest bounds-answered-from-a-budget-of-three
  ;; worked by hand: two pivots and the pass that answers, for each side of
  ;; a region whose origin is feasible. Three steps are enough for each,
  ;; and the operation takes six.
  (let ((operation (region-operation :bounds (region-thirds-problem) '(+ x y))))
    (dolist (backend (list (new-backend) (make-instance 'cold-backend)))
      (multiple-value-bind (answer reported) (budget-run-on backend operation 3 nil)
        (ok (equal answer '(0 2/3 :bounds)))
        (ok (null reported)))
      (multiple-value-bind (answer reported) (budget-run-on backend operation 2 nil)
        (ok (equal answer '(nil nil :budget)))
        (ok (equal reported '(2)))))
    (let ((backend (new-backend)))
      (budget-run-on backend operation 3 nil)
      (ok (equal (operation-counts backend) '(6 4 1))))))

(deftest steps-allowed-to-one-optimisation-are-not-the-next-ones
  ;; each runs out of its own budget, however much the first was allowed
  (dolist (backend (list (new-backend) (make-instance 'cold-backend)))
    (multiple-value-bind (answer reported)
        (budget-run-on backend
                       (region-operation :bounds (region-thirds-problem) '(+ x y))
                       0 1000)
      (ok (equal answer '(0 2/3 :bounds)))
      (ok (equal reported '(0 0))))))
