(in-package #:optimize-backend-simplex/tests)

;;; 0.2.0: :integer and :boolean variables by branch and bound over exact LP
;;; relaxations. Problems worked out by hand, what each kind of answer
;;; carries, the reference backend as oracle, and problems beyond its reach
;;; whose optimum is known by construction.

(defun relaxation (problem)
  "PROBLEM with every variable real, in the same range."
  (make-problem :variables (loop for variable in (problem-variables problem)
                                 collect (list (variable-name variable)
                                               :lower (variable-lower variable)
                                               :upper (variable-upper variable)))
                :constraints (problem-constraints problem)
                :objective (problem-objective problem)))

(defun relaxed-objective (problem)
  (solution-objective (solve (relaxation problem) :backend (new-backend))))

;;; A knapsack whose relaxation is fractional

(defun four-item-knapsack ()
  "Maximise 8a + 11b + 6c + 4d over Booleans on weight: 5a + 7b + 4c + 3d
<= 14. The relaxation takes a, b and half of c: 22. The best integer point
is {b c d}: 21, of weight 14."
  (make-problem
   :variables '((a :kind :boolean) (b :kind :boolean) (c :kind :boolean) (d :kind :boolean))
   :constraints '((:constraint weight (<= (+ (* 5 a) (* 7 b) (* 4 c) (* 3 d)) 14)))
   :objective '(:maximize (+ (* 8 a) (* 11 b) (* 6 c) (* 4 d)))))

(deftest a-knapsack-whose-relaxation-is-fractional
  (let ((problem (four-item-knapsack)))
    ;; the premises, without the backend's search
    (ok (eql (relaxed-objective problem) 22))
    (ok (equal (multiple-value-list (brute-force-optimum problem))
               '(21 ((a . 0) (b . 1) (c . 1) (d . 1)))))
    (multiple-value-bind (solution backend) (solve-fresh problem)
      (expect-found-by-search problem solution 21)
      (ok (equal (solution-values solution) '((a . 0) (b . 1) (c . 1) (d . 1))))
      (ok (eq (solution-problem solution) problem))
      (ok (> (simplex-backend-nodes backend) 1)))))

;;; The relaxation's optimum is an integer point: the answer of 0.1.x, duals
;;; and certificate included, in one node

(deftest an-integral-relaxation-is-answered-at-the-root
  ;; maximise 3x + 2y on c: x + y <= 4, d: x <= 3: (3, 1), duals 2 and 1
  (let ((problem (make-problem
                  :variables '((x :kind :integer :lower 0 :upper 5)
                               (y :kind :integer :lower 0 :upper 5))
                  :constraints '((:constraint c (<= (+ x y) 4))
                                 (:constraint d (<= x 3)))
                  :objective '(:maximize (+ (* 3 x) (* 2 y))))))
    (multiple-value-bind (solution backend) (solve-fresh problem)
      (expect-found-at-the-root problem solution 11)
      (ok (equal (solution-values solution) '((x . 3) (y . 1))))
      (ok (equal (solution-duals solution) '((c . 2) (d . 1))))
      (ok (eql (simplex-backend-nodes backend) 1)))))

(deftest an-assignment-by-hand
  ;; six permutations cost 14, 20, 9, 10, 21 and 16: worker 0 takes task 1,
  ;; 1 takes 0, 2 takes 2. The assignment polytope has integer vertices and
  ;; the optimum is unique, so the relaxation answers.
  (let* ((costs '((9 2 7) (6 4 3) (5 8 1)))
         (problem (assignment-problem costs)))
    (ok (eql (assignment-optimum costs) 9))
    (multiple-value-bind (solution backend) (solve-fresh problem)
      (expect-found-at-the-root problem solution 9)
      (ok (equal (loop for (name . value) in (solution-values solution)
                       when (eql value 1) collect name)
                 '(x-0-1 x-1-0 x-2-2)))
      (ok (eql (simplex-backend-nodes backend) 1)))))

;;; Set covers

(deftest a-set-cover-by-hand
  ;; Three sets, each pair shares one element: the relaxation takes half of
  ;; each (3/2), an integer cover needs two.
  (let ((problem (cover-problem '((0 2) (0 1) (1 2)) '(1 1 1))))
    (ok (eql (relaxed-objective problem) 3/2))
    (ok (eql (brute-force-optimum problem) 2))
    (expect-found-by-search problem (solve-fresh problem) 2)))

(deftest a-weighted-set-cover
  (let ((problem (cover-problem '((0 1 2) (2 3) (3 4 5) (0 5 6) (1 4) (2 6) (1 3 6) (0 4))
                                '(3 2 3 4 2 2 3 2))))
    (let ((optimum (brute-force-optimum problem))
          (solution (solve-fresh problem)))
      (ok (eq (solution-status solution) :optimal))
      (ok (eql (solution-objective solution) optimum))
      (expect-integer-point problem solution)
      (ok (eql (solution-bound solution) optimum)))))

;;; Mixed: the integer part is an integer, the rest is exact

(deftest a-mixed-problem-with-an-exact-third
  ;; maximise n + y on cap: 2n <= 5, link: 3y <= 2 + n. The relaxation is at
  ;; (5/2, 3/2): 4. With n = 2, y = 4/3: 10/3; n = 3 breaks cap.
  (let ((problem (make-problem
                  :variables '((n :kind :integer :lower 0 :upper 3) (y :lower 0))
                  :constraints '((:constraint cap (<= (* 2 n) 5))
                                 (:constraint link (<= (* 3 y) (+ 2 n))))
                  :objective '(:maximize (+ n y)))))
    (ok (eql (relaxed-objective problem) 4))
    (let ((solution (solve-fresh problem)))
      (expect-found-by-search problem solution 10/3)
      (ok (equal (solution-values solution) '((n . 2) (y . 4/3)))))))

;;; Booleans and their bounds

(deftest booleans-and-their-bounds
  ;; b is held at 1, so room: 2a + 2b + 2c <= 3 leaves nothing for a and c;
  ;; the relaxation takes half of a: 7/2
  (let ((problem (make-problem
                  :variables '((a :kind :boolean) (b :kind :boolean :lower 1) (c :kind :boolean))
                  :constraints '((:constraint room (<= (+ (* 2 a) (* 2 b) (* 2 c)) 3)))
                  :objective '(:maximize (+ (* 3 a) (* 2 b) (* 2 c))))))
    (ok (eql (relaxed-objective problem) 7/2))
    (let ((solution (solve-fresh problem)))
      (expect-found-by-search problem solution 2)
      (ok (equal (solution-values solution) '((a . 0) (b . 1) (c . 0))))))
  ;; a Boolean held at 0 by its own upper bound: integral at the root
  (let ((problem (make-problem :variables '((a :kind :boolean) (c :kind :boolean :upper 0))
                               :objective '(:maximize (+ a (* 2 c))))))
    (let ((solution (solve-fresh problem)))
      (expect-found-at-the-root problem solution 1)
      (ok (equal (solution-values solution) '((a . 1) (c . 0))))))
  ;; an empty range is an infeasible relaxation: Farkas on the two bounds
  (let* ((problem (make-problem :variables '((e :kind :boolean :lower 2))
                                :objective '(:minimize e)))
         (solution (solve-fresh problem))
         (certificate (solution-certificate solution)))
    (ok (eq (solution-status solution) :infeasible))
    (ok (eq (first certificate) :infeasible))
    (ok (eq t (check-certificate problem certificate)))
    (ok (null (set-exclusive-or (mapcar #'car (getf (rest certificate) :multipliers))
                                '((:lower e) (:upper e))
                                :test #'equal)))))

;;; Equality rows

(defun line-problem (rhs &key (objective '(:minimize (+ x y))))
  "line: 2x + 3y = RHS over integers in [0, 10]."
  (make-problem :variables '((x :kind :integer :lower 0 :upper 10)
                             (y :kind :integer :lower 0 :upper 10))
                :constraints `((:constraint line (= (+ (* 2 x) (* 3 y)) ,rhs)))
                :objective objective))

(deftest equality-rows
  ;; 2x + 3y = 13: the relaxation is at (0, 13/3); the integer points are
  ;; (2, 3) and (5, 1)
  (let ((problem (line-problem 13)))
    (ok (eql (relaxed-objective problem) 13/3))
    (let ((solution (solve-fresh problem)))
      (expect-found-by-search problem solution 5)
      (ok (equal (solution-values solution) '((x . 2) (y . 3))))))
  ;; the other way along the line
  (let* ((problem (line-problem 13 :objective '(:maximize (+ x y))))
         (solution (solve-fresh problem)))
    (expect-found-by-search problem solution 6)
    (ok (equal (solution-values solution) '((x . 5) (y . 1)))))
  ;; no objective: any integer point of the line is the answer
  (let* ((problem (line-problem 13 :objective nil))
         (solution (solve-fresh problem)))
    (ok (eq (solution-status solution) :optimal))
    (ok (null (solution-objective solution)))
    (ok (null (solution-bound solution)))
    (ok (member (solution-values solution)
                '(((x . 2) (y . 3)) ((x . 5) (y . 1)))
                :test #'equal))
    (ok (eq t (check-certificate problem (solution-certificate solution))))))

;;; Negative bounds: floor and ceiling below zero

(deftest negative-bounds
  ;; maximise 2x + y on half: 2x <= -3, x in [-5, -1], y in [-4, 2]: the
  ;; relaxation is at (-3/2, 2): -1; below it x = -2: -2
  (let ((problem (make-problem
                  :variables '((x :kind :integer :lower -5 :upper -1)
                               (y :kind :integer :lower -4 :upper 2))
                  :constraints '((:constraint half (<= (* 2 x) -3)))
                  :objective '(:maximize (+ (* 2 x) y)))))
    (ok (eql (relaxed-objective problem) -1))
    (ok (equal (multiple-value-list (brute-force-optimum problem))
               '(-2 ((x . -2) (y . 2)))))
    (let ((solution (solve-fresh problem)))
      (expect-found-by-search problem solution -2)
      (ok (equal (solution-values solution) '((x . -2) (y . 2)))))))

;;; Infeasible: at the root with Farkas, by search with nothing

(defun expect-infeasible-by-search (problem solution)
  (ok (eq (solution-status solution) :infeasible))
  (ok (null (solution-certificate solution)))
  (ok (null (solution-values solution)))
  (ok (null (solution-objective solution)))
  (ok (null (solution-duals solution)))
  (ok (null (solution-gap solution)))
  (ok (solution-exact-p solution))
  (ok (eq (solution-problem solution) problem)))

(defun thirds-problem (&rest more)
  "A Boolean n between 1/3 and 2/3: the relaxation has points, the integers
have none. MORE: variables after n, then the objective."
  (make-problem :variables (cons '(n :kind :boolean) (butlast more))
                :constraints '((:constraint lo (>= (* 3 n) 1))
                               (:constraint hi (<= (* 3 n) 2)))
                :objective (first (last more))))

(deftest a-feasible-relaxation-without-an-integer-point
  (let ((problem (thirds-problem '(:maximize n))))
    (ok (eql (relaxed-objective problem) 2/3))
    (expect-infeasible-by-search problem (solve-fresh problem)))
  ;; without an objective
  (let ((problem (thirds-problem nil)))
    (expect-infeasible-by-search problem (solve-fresh problem)))
  ;; parity: 2x + 4y = 7 has no integer point
  (let ((problem (make-problem :variables '((x :kind :integer :lower 0 :upper 5)
                                            (y :kind :integer :lower 0 :upper 5))
                               :constraints '((:constraint even (= (+ (* 2 x) (* 4 y)) 7)))
                               :objective '(:minimize (+ x y)))))
    (ok (eq (solution-status (solve (relaxation problem) :backend (new-backend))) :optimal))
    (ok (null (brute-force-optimum problem)))
    (expect-infeasible-by-search problem (solve-fresh problem))))

(deftest an-infeasible-relaxation-keeps-its-farkas-certificate
  (let ((problem (make-problem :variables '((x :kind :integer :lower 0 :upper 9)
                                            (b :kind :boolean))
                               :constraints '((:constraint lo (>= (+ x b) 12)))
                               :objective '(:minimize x))))
    (multiple-value-bind (solution backend) (solve-fresh problem)
      (let ((certificate (solution-certificate solution)))
        (ok (eq (solution-status solution) :infeasible))
        (ok (eq (first certificate) :infeasible))
        (ok (eq t (check-certificate problem certificate)))
        (ok (null (solution-values solution)))
        (ok (eql (simplex-backend-nodes backend) 1))))))

;;; Unbounded

(defun expect-unbounded (problem solution)
  "SOLUTION is :UNBOUNDED with a certificate that holds and whose point is
an integer point."
  (let ((certificate (solution-certificate solution)))
    (ok (eq (solution-status solution) :unbounded))
    (ok (eq (first certificate) :unbounded))
    (ok (eq t (check-certificate problem certificate)))
    (ok (eq t (problem-integral-p problem (getf (rest certificate) :values))))
    (ok (feasible-point-p problem (getf (rest certificate) :values)))
    (ok (consp (getf (rest certificate) :ray)))
    (ok (null (solution-values solution)))
    (ok (null (solution-objective solution)))
    (ok (null (solution-bound solution)))
    (ok (null (solution-gap solution)))
    (ok (solution-exact-p solution))))

(deftest unbounded-with-an-integer-point
  ;; the relaxation's own point is an integer point: n = 0, for ever up
  (let ((problem (make-problem :variables '((n :kind :integer :lower 0))
                               :objective '(:maximize n))))
    (multiple-value-bind (solution backend) (solve-fresh problem)
      (expect-unbounded problem solution)
      (ok (eql (simplex-backend-nodes backend) 1))))
  ;; A strip around x = y, from x >= 1/2 up: no vertex of the relaxation is
  ;; an integer point ((1/2, 0) and (1/2, 1)), the diagonal has them all.
  (let ((problem (make-problem
                  :variables '((x :kind :integer) (y :kind :integer))
                  :constraints '((:constraint above (<= (- y x) 1/2))
                                 (:constraint below (<= (- (* 2 x) (* 2 y)) 1))
                                 (:constraint from (>= (* 2 x) 1)))
                  :objective '(:maximize (+ x y)))))
    (multiple-value-bind (solution backend) (solve-fresh problem)
      (expect-unbounded problem solution)
      (ok (> (simplex-backend-nodes backend) 1))))
  ;; mixed: the real variable runs away from y >= n + 1/2, and n, an
  ;; integer from 3/2 up, is found
  (let ((problem (make-problem
                  :variables '((n :kind :integer :lower 0 :upper 4) (y :lower 0))
                  :constraints '((:constraint low (>= (* 2 n) 3))
                                 (:constraint far (>= (- y n) 1/2)))
                  :objective '(:maximize (+ n y)))))
    (expect-unbounded problem (solve-fresh problem))))

(deftest an-unbounded-relaxation-without-an-integer-point
  ;; y runs away, and n has nowhere to be
  (let ((problem (thirds-problem '(y :lower 0) '(:maximize y))))
    (ok (eq (solution-status (solve (relaxation problem) :backend (new-backend))) :unbounded))
    (expect-infeasible-by-search problem (solve-fresh problem))))

;;; Not built: quadratic nodes

(deftest integer-and-quadratic-is-refused
  (let ((problem (make-problem :variables '((n :kind :integer :lower 0 :upper 3))
                               :objective '(:minimize (square (- n 3/2))))))
    (ok (signals (setf *sink* (solve problem :backend (new-backend)))
                 'optimize-unsupported))
    (ok (equal (handler-case (solve problem :backend (new-backend))
                 (optimize-unsupported (condition)
                   (optimize-unsupported-missing condition)))
               '(:quadratic)))))

;;; The reference backend as oracle

(defun expect-integer-reference-answer (problem)
  (let* ((expected (solve problem :backend (reference)))
         (actual (solve problem :backend (new-backend)))
         (status (solution-status actual))
         (certificate (solution-certificate actual)))
    (ok (eq status (solution-status expected)))
    (ok (eql (solution-objective actual) (solution-objective expected)))
    (ok (solution-exact-p actual))
    (ecase status
      (:optimal
       (expect-integer-point problem actual)
       (ok (member (first certificate) '(:optimal :feasible)))
       (when (solution-objective actual)
         (ok (eql (solution-bound actual) (solution-objective actual)))))
      (:infeasible
       (ok (null (solution-values actual)))
       (when certificate
         (ok (eq (first certificate) :infeasible))
         (ok (eq t (check-certificate problem certificate)))))
      (:unbounded
       (expect-unbounded problem actual)))))

(deftest-parametrize generated-integer-problems-equal-the-reference
    ((seed) :rows (loop for seed from 3000 below 3060 collect (list seed)))
  (expect-integer-reference-answer (random-integer-problem seed)))

(deftest-parametrize generated-pure-integer-problems-equal-the-reference
    ((seed) :rows (loop for seed from 3100 below 3140 collect (list seed)))
  (expect-integer-reference-answer
   (random-integer-problem seed :variables 4 :constraints 3 :reals 0)))

(deftest-parametrize generated-zero-one-problems-equal-the-reference
    ((seed) :rows (loop for seed from 3200 below 3260 collect (list seed)))
  (expect-integer-reference-answer (random-zero-one-problem seed)))

(deftest-parametrize generated-wider-zero-one-problems-equal-the-reference
    ((seed) :rows (loop for seed from 3300 below 3330 collect (list seed)))
  (expect-integer-reference-answer (random-zero-one-problem seed :variables 5 :constraints 4)))

;;; Beyond the reference's reach

(deftest-parametrize larger-knapsacks
    ((items seed) :rows '((20 1) (20 2) (20 3) (25 1) (25 2) (30 1) (30 2) (30 3) (30 4)))
  (multiple-value-bind (problem optimum) (seeded-knapsack seed items)
    (let ((solution (solve-fresh problem)))
      (ok (eq (solution-status solution) :optimal))
      (ok (eql (solution-objective solution) optimum))
      (expect-integer-point problem solution)
      (ok (eql (solution-bound solution) optimum)))))

(deftest-parametrize assignments-of-six
    ((seed) :rows '((1) (2) (3)))
  ;; 36 Booleans, 12 equalities: an integer vertex, so duals and the
  ;; :OPTIMAL certificate
  (let* ((costs (seeded-table seed 6 20))
         (problem (assignment-problem costs))
         (solution (solve-fresh problem)))
    (ok (eq (solution-status solution) :optimal))
    (ok (eql (solution-objective solution) (assignment-optimum costs)))
    (expect-integer-point problem solution)
    (ok (eq (first (solution-certificate solution)) :optimal))))

(deftest-parametrize assignments-of-six-within-a-load
    ((seed) :rows '((1) (2) (3) (5) (6)))
  ;; one more row, and the vertices are no longer integer points
  (let* ((costs (seeded-table seed 6 20))
         (loads (seeded-table (+ 100 seed) 6 9))
         (optimum (assignment-optimum costs loads 18))
         (problem (assignment-problem costs loads 18))
         (solution (solve-fresh problem)))
    (ok (integerp optimum))
    (ok (eq (solution-status solution) :optimal))
    (ok (eql (solution-objective solution) optimum))
    (expect-integer-point problem solution)))

;;; Strengths and :lex: the protocol's stages, each an integer problem

(deftest strengths-with-integer-variables
  ;; want: 3n = 8 is missed by 1 at n = 3 and by 2 at n = 2; then half:
  ;; y = 5/2 with room: n + y <= 5 leaves y = 2
  (let* ((problem (make-problem
                   :variables '((n :kind :integer :lower 0 :upper 6) (y :lower 0 :upper 10))
                   :constraints '((:constraint room (<= (+ n y) 5))
                                  (:constraint want (= (* 3 n) 8) :strength :strong)
                                  (:constraint half (= y 5/2) :strength :medium))))
         (solution (solve-fresh problem)))
    (ok (eq (solution-status solution) :optimal))
    (ok (equal (solution-values solution) '((n . 3) (y . 2))))
    (ok (equal (solution-violations solution) '((want . 1) (half . 1/2))))
    (ok (null (solution-bound solution)))
    (ok (eq (solution-problem solution) problem))))

(deftest lex-objectives-with-integer-variables
  ;; three items fit two ways, {a c d} of weight 12 and {b c d} of 14
  (let ((solution (solve-fresh
                   (make-problem
                    :variables '((a :kind :boolean) (b :kind :boolean)
                                 (c :kind :boolean) (d :kind :boolean))
                    :constraints '((:constraint weight
                                    (<= (+ (* 5 a) (* 7 b) (* 4 c) (* 3 d)) 14)))
                    :objective '(:lex (:maximize (+ a b c d))
                                 (:minimize (+ (* 5 a) (* 7 b) (* 4 c) (* 3 d))))))))
    (ok (eq (solution-status solution) :optimal))
    (ok (equal (solution-values solution) '((a . 1) (b . 0) (c . 1) (d . 1))))
    (ok (equal (solution-objective solution) '(3 12)))
    (ok (null (solution-bound solution)))))

(deftest-parametrize generated-lex-zero-one-problems-equal-the-reference
    ((seed) :rows (loop for seed from 3400 below 3420 collect (list seed)))
  (let* ((problem (random-zero-one-problem seed :lex t))
         (expected (solve problem :backend (reference)))
         (actual (solve problem :backend (new-backend))))
    (ok (eq (solution-status actual) (solution-status expected)))
    (ok (equal (solution-objective actual) (solution-objective expected)))
    (when (eq (solution-status actual) :optimal)
      (ok (feasible-point-p problem (solution-values actual)))
      (ok (eq t (problem-integral-p problem (solution-values actual)))))))

;;; A session: the protocol's re-solving session on this backend

(deftest a-session-with-an-integer-variable
  (flet ((update-of (session)
           (multiple-value-list (update session))))
    (let ((session (make-session
                    (make-problem :variables '((n :kind :integer :lower 0 :upper 9))
                                  :constraints '((:constraint cap (<= (* 3 n) 20)))
                                  :objective '(:maximize n))
                    :backend (new-backend))))
      (ok (equal (update-of session) '(((n nil 6)) :optimal)))
      (ok (eq (add-constraint session '(:constraint tight (<= (* 4 n) 10))) 'tight))
      (ok (equal (update-of session) '(((n 6 2)) :optimal)))
      (ok (eq (add-variable session '(m :kind :integer :lower 0 :upper 3)) 'm))
      (ok (eq (add-constraint session '(:constraint both (= (+ n m) 4))) 'both))
      (ok (equal (update-of session) '(((m nil 2)) :optimal)))
      (ok (equal (session-values session) '((n . 2) (m . 2))))
      ;; no integer point left: the values stay
      (ok (eq (add-constraint session '(:constraint odd (= (* 2 m) 3))) 'odd))
      (ok (equal (update-of session) '(nil :infeasible)))
      (ok (equal (session-values session) '((n . 2) (m . 2))))
      (ok (eq t (remove-constraint session 'odd)))
      (ok (equal (update-of session) '(nil :optimal))))))
