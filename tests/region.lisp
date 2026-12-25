(in-package #:optimize-backend-simplex/tests)

;;; optimize-backend-simplex 0.3.0: the region of a problem. IMPLIED-BOUNDS
;;; and ENTAILS-P are answered by the backend's own methods, PROJECT by the
;;; protocol's elimination, which asks this backend for bounds. This file
;;; pins the answers: worked by hand on fixed problems, equal to the
;;; reference backend's (the protocol's default methods) on generated ones,
;;; and equal to two ordinary solves on problems the reference cannot reach.
;;; Evidence is never compared with EQUAL: CHECK-ENTAILMENT reads it. What an
;;; operation costs is in region-cost.lisp.

(defun bounds-of (problem expression &rest keys)
  "The three values of IMPLIED-BOUNDS on a fresh backend, as a list."
  (multiple-value-list
   (apply #'implied-bounds problem expression :backend (new-backend) keys)))

(defun projection-of (problem variables &optional (backend (new-backend)))
  "(form status) of PROJECT; the form is NIL when there is no result."
  (multiple-value-bind (result status) (project problem variables :backend backend)
    (list (and result (problem-form result)) status)))

(defun expect-entailment (problem constraint entailed-p)
  "A fresh backend decides CONSTRAINT on the region of PROBLEM as ENTAILED-P,
with evidence of the kind the answer needs, which CHECK-ENTAILMENT accepts.
Returns the evidence."
  (multiple-value-bind (answer evidence decided-p)
      (entails-p problem constraint :backend (new-backend))
    (ok (eq (and answer t) entailed-p))
    (ok (eq decided-p t))
    (ok (consp evidence))
    (ok (and (consp evidence)
             (member (first evidence)
                     (if entailed-p '(:entailed :infeasible) '(:not-entailed)))))
    (ok (eq (check-entailment problem constraint evidence) t))
    evidence))

(defun evidence-keys (evidence)
  (loop for key in (rest evidence) by #'cddr collect key))

(defun multipliers-without-zeros (multipliers)
  "MULTIPLIERS, ((row-id . number) ...), without the zeros, by the name of the id."
  (sort (remove 0 (copy-alist multipliers) :key #'cdr)
        #'string< :key (lambda (entry) (string (car entry)))))

;;; Fixed problems, with the answers worked by hand

(defun region-thirds-problem ()
  "p: 2x + y <= 1, q: x + 2y <= 1, x >= 0, y >= 0: the quadrilateral with the
vertices (0 0), (1/2 0), (1/3 1/3) and (0 1/2)."
  (make-problem :variables '((x :lower 0) (y :lower 0))
                :constraints '((:constraint p (<= (+ (* 2 x) y) 1))
                               (:constraint q (<= (+ x (* 2 y)) 1)))))

(defun region-wedge-problem ()
  "r: x - y <= 1, x >= 0, y >= 0, unbounded along (1 1); z is in no row."
  (make-problem :variables '((x :lower 0) (y :lower 0) z)
                :constraints '((:constraint r (<= (- x y) 1)))))

(defun crossed-problem ()
  "lo: x >= 5 against hi: x <= 3: no point."
  (make-problem :variables '(x y)
                :constraints '((:constraint lo (>= x 5))
                               (:constraint hi (<= x 3)))))

(defun clash-problem ()
  "Two equalities that contradict each other: no point."
  (make-problem :variables '(x y)
                :constraints '((:constraint one (= (+ x y) 1))
                               (:constraint two (= (+ x y) 2)))))

(defun never-problem ()
  "A constant row that is false: no point."
  (make-problem :variables '(x)
                :constraints '((:constraint never (<= 1 0)))))

(defun segment-problem ()
  "e: x + y = 3, d: x - y <= 1, x >= 0: the segment from (0 3) to (2 1)."
  (make-problem :variables '((x :lower 0) y)
                :constraints '((:constraint e (= (+ x y) 3))
                               (:constraint d (<= (- x y) 1)))))

(defun diamond-problem ()
  "Free variables: a: x + y <= 4, b: x - y <= 2, c: y - x <= 2,
d: x + y >= 0. The square with the vertices (3 1), (1 3), (1 -1), (-1 1)."
  (make-problem :variables '(x y)
                :constraints '((:constraint a (<= (+ x y) 4))
                               (:constraint b (<= (- x y) 2))
                               (:constraint c (<= (- y x) 2))
                               (:constraint d (>= (+ x y) 0)))))

(defun cluttered-problem ()
  "x <= 2 three times over, y <= 3, lo: x + y >= 0, a row that is far away
and two constant rows that hold: the triangle (2 -2), (2 3), (-3 3)."
  (make-problem :variables '(x (y :upper 3))
                :constraints '((:constraint a (<= x 2))
                               (:constraint again (<= x 2))
                               (:constraint twice (<= (* 2 x) 4))
                               (:constraint far (<= (+ x y) 10))
                               (:constraint always (<= (- x x) 1))
                               (:constraint nothing (= (- y y) 0))
                               (:constraint lo (>= (+ x y) 0)))))

(defun corner-problem ()
  "x >= 0, y >= 0, s: x + y <= 0: the origin alone, a degenerate vertex."
  (make-problem :variables '((x :lower 0) (y :lower 0))
                :constraints '((:constraint s (<= (+ x y) 0)))))

(defun halves-problem ()
  "n an integer in [0, 3] with r: 2n <= 3; b a Boolean with g: 3b >= 1; m an
integer with h: 2m = 1. No integer point at all; the relaxation is the box
n in [0, 3/2], b in [1/3, 1], m = 1/2."
  (make-problem :variables '((n :kind :integer :lower 0 :upper 3)
                             (b :kind :boolean)
                             (m :kind :integer))
                :constraints '((:constraint r (<= (* 2 n) 3))
                               (:constraint g (>= (* 3 b) 1))
                               (:constraint h (= (* 2 m) 1)))))

(defun pairs-problem ()
  "Integers n, m >= 0 with k: 2n + 2m <= 3. The integer points have
n + m <= 1; the relaxation reaches 3/2."
  (make-problem :variables '((n :kind :integer :lower 0) (m :kind :integer :lower 0))
                :constraints '((:constraint k (<= (+ (* 2 n) (* 2 m)) 3)))
                :objective '(:maximize (+ n m))))

(defparameter *beale-objective* '(+ (* -3/4 x1) (* 150 x2) (* -1/50 x3) (* 6 x4)))
(defparameter *chvatal-objective* '(+ (* 10 x1) (* -57 x2) (* -9 x3) (* -24 x4)))

(defun region-fixture (name)
  (ecase name
    (thirds (region-thirds-problem))
    (wedge (region-wedge-problem))
    (crossed (crossed-problem))
    (clash (clash-problem))
    (never (never-problem))
    (segment (segment-problem))
    (diamond (diamond-problem))
    (cluttered (cluttered-problem))
    (corner (corner-problem))
    (halves (halves-problem))
    (pairs (pairs-problem))
    (beale (beale-problem))
    (chvatal (chvatal-problem))))

(defun fixture-expression (expression)
  "EXPRESSION, or the objective a name stands for."
  (case expression
    (beale-objective *beale-objective*)
    (chvatal-objective *chvatal-objective*)
    (t expression)))

;;; IMPLIED-BOUNDS

(deftest-parametrize bounds-worked-by-hand
    ((name expression lower upper)
     :rows '(;; exact thirds: the vertex (1/3 1/3)
             (thirds (+ x y) 0 2/3)
             (thirds x 0 1/2)
             (thirds (- x y) -1/2 1/2)
             (thirds (+ x (* 2 y)) 0 1)
             (thirds (- (* 2 x) y) -1/2 1)
             ;; the constant is part of the bounds
             (thirds (+ (* 3 x) (* 3 y) 1/3) 1/3 7/3)
             (thirds (- x 1/3) -1/3 1/6)
             ;; a constant has itself as both bounds
             (thirds 7 7 7)
             (thirds (- x x) 0 0)
             (wedge 5 5 5)
             ;; unbounded sides
             (wedge x 0 nil)
             (wedge (- x y) nil 1)
             (wedge (- y x) -1 nil)
             (wedge (+ x y) 0 nil)
             ;; a variable in no row is free
             (wedge z nil nil)
             (wedge (+ x z) nil nil)
             (wedge (- z z) 0 0)
             ;; an equality
             (segment x 0 2)
             (segment y 1 3)
             (segment (+ x y) 3 3)
             (segment (- x y) -3 1)
             (segment (+ (* 2 x) y) 3 5)
             ;; free variables, negative values
             (diamond x -1 3)
             (diamond y -1 3)
             (diamond (- x y) -2 2)
             (diamond (+ x y) 0 4)
             (diamond (+ (* 2 x) y) -1 7)
             ;; redundant and constant rows
             (cluttered x -3 2)
             (cluttered y -2 3)
             (cluttered (+ x y) 0 5)
             (cluttered (- x y) -6 4)
             ;; a degenerate vertex
             (corner x 0 0)
             (corner (+ x y) 0 0)
             (corner (- x y) 0 0)
             ;; the cycling examples: the rows of Beale and of Chvatal
             (beale beale-objective -1/20 nil)
             (beale x3 0 1)
             (beale x1 0 nil)
             (beale (+ (* 1/4 x1) (* -60 x2) (* -1/25 x3) (* 9 x4)) nil 0)
             (chvatal chvatal-objective nil 1)
             (chvatal x1 0 1)))
  (ok (equal (bounds-of (region-fixture name) (fixture-expression expression))
             (list lower upper :bounds))))

(deftest-parametrize bounds-of-an-empty-region
    ((name expression)
     :rows '((crossed x) (crossed y) (crossed 7) (crossed (- x x))
             (clash x) (clash (+ x y))
             (never x) (never 0)))
  (ok (equal (bounds-of (region-fixture name) expression) '(nil nil :infeasible))))

(deftest bounds-ignore-the-objective-and-soft-rows
  ;; PAIRS maximises n + m: the objective has no part in the region
  (ok (equal (bounds-of (pairs-problem) '(- n m)) '(-3/2 3/2 :bounds)))
  (let ((problem (make-problem
                  :variables '((x :lower 0) (y :lower 0))
                  :constraints '((:constraint p (<= (+ (* 2 x) y) 1))
                                 (:constraint wish (<= x 0) :strength :strong)
                                 (:constraint q (<= (+ x (* 2 y)) 1)))
                  :objective '(:minimize y))))
    (ok (equal (bounds-of problem '(+ x y)) '(0 2/3 :bounds)))
    (ok (equal (bounds-of problem 'x) '(0 1/2 :bounds)))))

;;; ENTAILS-P

(deftest-parametrize entailment-worked-by-hand
    ((name constraint entailed-p)
     :rows '(;; exact thirds
             (thirds (<= (+ x y) 2/3) t)
             (thirds (<= (+ x y) 3/5) nil)
             (thirds (<= (+ (* 3 x) (* 3 y)) 2) t)
             (thirds (>= (+ x y) 0) t)
             (thirds (>= x 1/100) nil)
             (thirds (<= x 1/2) t)
             (thirds (<= x y) nil)
             (thirds (>= (- x y) -1/2) t)
             ;; variables on both sides, and a constant on the left
             (thirds (<= (+ x 1/3) (- 1 y)) t)
             (thirds (>= 2/3 (+ x y)) t)
             (thirds (>= 3/5 (+ x y)) nil)
             ;; constant constraints
             (thirds (<= 0 1) t)
             (thirds (<= 1 0) nil)
             (thirds (= (- x x) 0) t)
             (thirds (= 1 2) nil)
             (thirds (>= (- y y) 1) nil)
             ;; equalities: both directions are needed
             (segment (= (+ x y) 3) t)
             (segment (= (+ (* 2 x) (* 2 y)) 6) t)
             (segment (= x (- 3 y)) t)
             (segment (= (- x y) 1) nil)
             (segment (= (- x y) -3) nil)
             (segment (= x 1) nil)
             (segment (<= x 2) t)
             (segment (<= x 3/2) nil)
             (segment (>= y 1) t)
             (segment (>= y 3/2) nil)
             ;; free variables
             (diamond (<= x 3) t)
             (diamond (>= y -1) t)
             (diamond (<= (+ (* 2 x) y) 7) t)
             (diamond (<= (+ (* 2 x) y) 6) nil)
             (diamond (>= x 0) nil)
             (diamond (= (+ x y) 3) nil)
             ;; redundant and constant rows
             (cluttered (<= (+ x y) 5) t)
             (cluttered (<= (+ x y) 10) t)
             (cluttered (<= (+ x y) 4) nil)
             (cluttered (>= x -3) t)
             (cluttered (>= (- x y) -6) t)
             (cluttered (>= (- x y) -5) nil)
             ;; a degenerate vertex
             (corner (= x 0) t)
             (corner (= (- x y) 0) t)
             (corner (<= (+ x y) -1/1000) nil)
             ;; the cycling examples
             (beale (<= x3 1) t)
             (beale (>= (+ (* -3/4 x1) (* 150 x2) (* -1/50 x3) (* 6 x4)) -1/20) t)
             (beale (>= (+ (* -3/4 x1) (* 150 x2) (* -1/50 x3) (* 6 x4)) 0) nil)
             (beale (<= (+ (* -3/4 x1) (* 150 x2) (* -1/50 x3) (* 6 x4)) 1000) nil)
             (chvatal (<= (+ (* 10 x1) (* -57 x2) (* -9 x3) (* -24 x4)) 1) t)
             (chvatal (<= (+ (* 10 x1) (* -57 x2) (* -9 x3) (* -24 x4)) 999/1000) nil)
             (chvatal (>= (+ (* 10 x1) (* -57 x2) (* -9 x3) (* -24 x4)) -1000) nil)
             ;; an unbounded region: what it does entail
             (wedge (<= (- x y) 1) t)
             (wedge (>= (+ x y) 0) t)
             (wedge (>= (- y x) -1) t)
             (wedge (= (- z z) 0) t)))
  (let ((evidence (expect-entailment (region-fixture name) constraint entailed-p)))
    ;; none of these regions is empty
    (ok (eq (first evidence) (if entailed-p :entailed :not-entailed)))))

(deftest-parametrize a-named-constraint-is-its-relation
    ((constraint entailed-p)
     :rows '(((:constraint top (<= (+ x y) 2/3)) t)
             ((:constraint p (<= (+ x y) 3/5)) nil)
             ((:constraint 7 (= (- x x) 0)) t)))
  (expect-entailment (region-thirds-problem) constraint entailed-p))

(deftest-parametrize entailed-evidence-names-its-sides
    ((name constraint keys)
     :rows '((thirds (<= (+ x y) 2/3) (:at-most))
             (thirds (>= (+ x y) 0) (:at-least))
             (segment (= (+ x y) 3) (:at-least :at-most))
             (corner (= (- x y) 0) (:at-least :at-most))
             (cluttered (= (- x x) 0) (:at-least :at-most))))
  (let ((evidence (expect-entailment (region-fixture name) constraint t)))
    (ok (eq (first evidence) :entailed))
    (ok (equal (sort (copy-list (evidence-keys evidence)) #'string<) keys))))

(deftest multipliers-at-a-vertex-that-is-not-degenerate
  ;; the only combinations there are: (p + q) / 3 reads x + y <= 2/3, and
  ;; (a + b) / 2 reads x <= 3. With opposite signs for >=: (d - b) / 2 reads
  ;; y >= -1, and -d reads -x - y <= 0.
  (flet ((multipliers (problem constraint key)
           (multipliers-without-zeros
            (getf (rest (expect-entailment problem constraint t)) key))))
    (ok (equal (multipliers (region-thirds-problem) '(<= (+ x y) 2/3) :at-most)
               '((p . 1/3) (q . 1/3))))
    (ok (equal (multipliers (diamond-problem) '(<= x 3) :at-most)
               '((a . 1/2) (b . 1/2))))
    (ok (equal (multipliers (diamond-problem) '(>= y -1) :at-least)
               '((b . -1/2) (d . 1/2))))
    (ok (equal (multipliers (diamond-problem) '(<= (- 0 x y) 0) :at-most)
               '((d . -1))))))

(deftest-parametrize a-counterexample-far-along-a-ray
    ;; the vertices of the wedge, (0 0 0) and (1 0 0), break none of these:
    ;; the point has to be moved along a ray until the constraint fails
    ((constraint)
     :rows '(((<= x 100))
             ((<= (+ x y) 100000))
             ((<= y 7/2))
             ((>= (- x y) -1000))
             ((<= z 12))
             ((>= z -12))
             ((<= (+ x z) 1))
             ((= z 0))))
  (let* ((problem (region-wedge-problem))
         (evidence (expect-entailment problem constraint nil))
         (point (getf (rest evidence) :values)))
    (ok (eq (first evidence) :not-entailed))
    ;; the checker has accepted it; said again here in the problem's terms
    (ok (and (feasible-point-p problem point)
             (not (problem-satisfied-p
                   (make-problem :variables '(x y z) :constraints (list constraint))
                   point))))))

(deftest-parametrize an-empty-region-entails-everything
    ((name constraint)
     :rows '((crossed (<= x 0))
             (crossed (>= x 100))
             (crossed (= (+ x y) 17))
             (crossed (<= 1 0))
             (clash (= x 0))
             (clash (>= (+ x y) 3))
             (never (<= x -5))
             (never (= 1 2))))
  (let* ((problem (region-fixture name))
         (evidence (expect-entailment problem constraint t)))
    (ok (eq (first evidence) :infeasible))
    (ok (equal (evidence-keys evidence) '(:multipliers)))
    ;; it is the certificate of an infeasible solve
    (ok (eq (check-certificate problem evidence) t))))

;;; Integer and Boolean variables: the backend is given the region, so the
;;; answers are those of the relaxation

(deftest-parametrize bounds-are-those-of-the-relaxation
    ((name expression lower upper)
     :rows '((halves n 0 3/2)
             (halves b 1/3 1)
             (halves m 1/2 1/2)
             (halves (+ n b) 1/3 5/2)
             (pairs (+ n m) 0 3/2)
             (pairs n 0 3/2)))
  (let ((problem (region-fixture name)))
    (ok (equal (bounds-of problem expression) (list lower upper :bounds)))
    (ok (equal (bounds-of (problem-region problem) expression)
               (list lower upper :bounds)))))

(deftest-parametrize entailment-is-that-of-the-relaxation
    ((name constraint entailed-p)
     :rows '(;; true of every integer point, false on the relaxation
             (halves (<= n 1) nil)
             (halves (>= b 1) nil)
             (pairs (<= (+ n m) 1) nil)
             ;; HALVES has no integer point, and its relaxation is not empty
             (halves (<= n -1) nil)
             (halves (<= n 3/2) t)
             (halves (= m 1/2) t)
             (halves (>= (* 3 b) 1) t)
             (pairs (<= (+ n m) 3/2) t)))
  (let ((evidence (expect-entailment (region-fixture name) constraint entailed-p)))
    (ok (eq (first evidence) (if entailed-p :entailed :not-entailed)))))

(deftest a-solve-still-reads-the-kinds
  ;; the same backend, asked to solve: 1, not 3/2
  (let ((solution (solve (pairs-problem) :backend (new-backend))))
    (ok (eq (solution-status solution) :optimal))
    (ok (eql (solution-objective solution) 1))))

;;; The reference backend as oracle: it answers through the protocol's
;;; default methods

(defun problem-names (problem)
  (mapcar #'variable-name (problem-variables problem)))

(defun candidate-constraints (expression lower upper)
  "Constraints on EXPRESSION around its bounds: some hold on the region, some
do not."
  (append (and upper (list (list '<= expression upper)
                           (list '<= expression (- upper 1/2))
                           (list '= expression upper)))
          (and lower (list (list '>= expression lower)
                           (list '>= expression (+ lower 1/3))))
          (list (list '<= expression 0)
                (list '>= expression -1000)
                (list '= expression 1))))

(defun region-expressions (names)
  (list (first names)
        (list '+ (first names) (list '* -2 (second names)))
        (cons '+ names)
        (list '- 3 (first (last names)) (list '* 1/2 (first names)))))

(defun expect-reference-region (problem &key (projections t))
  (let ((names (problem-names problem)))
    (dolist (expression (region-expressions names))
      (let ((expected (multiple-value-list
                       (implied-bounds problem expression :backend (reference)))))
        (ok (equal (bounds-of problem expression) expected))
        (dolist (constraint (candidate-constraints expression (first expected) (second expected)))
          (expect-entailment problem constraint
                             (and (entails-p problem constraint :backend (reference)) t)))))
    (when projections
      (dolist (variables (list names (list (second names)) (rest names) '()))
        (ok (equal (projection-of problem variables)
                   (projection-of problem variables (reference))))))))

(deftest-parametrize generated-regions-equal-the-reference
    ((seed) :rows (loop for seed from 101 to 124 collect (list seed)))
  (expect-reference-region (random-problem seed)))

(deftest-parametrize generated-wider-regions-equal-the-reference
    ((seed) :rows (loop for seed from 201 to 212 collect (list seed)))
  (expect-reference-region (random-problem seed :variables 4 :constraints 5)))

(deftest-parametrize generated-five-variable-regions-equal-the-reference
    ;; the reference takes seconds for each of these
    ((seed) :rows '((301) (302)))
  (expect-reference-region (random-problem seed :variables 5 :constraints 6)
                           :projections nil))

(deftest-parametrize generated-integer-regions-equal-the-reference
    ((seed) :rows '((401) (402) (403) (404)))
  (let ((problem (random-integer-problem seed)))
    (expect-reference-region problem)
    ;; and the kinds play no part
    (dolist (expression (region-expressions (problem-names problem)))
      (ok (equal (bounds-of problem expression)
                 (bounds-of (problem-region problem) expression))))))

(deftest-parametrize generated-zero-one-regions-equal-the-reference
    ((seed) :rows '((501) (502)))
  (expect-reference-region (random-zero-one-problem seed)))

;;; Beyond the reference's reach: the bounds are the optima of two ordinary
;;; solves on the same backend, and what the bounds say of a constraint is
;;; what ENTAILS-P must say

(defun objective-problem (problem sense expression)
  "The region of PROBLEM, same rows and ids, with the objective (SENSE EXPRESSION)."
  (let ((form (rest (problem-form (problem-region problem)))))
    (make-problem :variables (getf form :variables)
                  :constraints (getf form :constraints)
                  :objective (list sense expression))))

(defun bounds-by-solving (problem expression)
  "What IMPLIED-BOUNDS must return, from a minimisation and a maximisation by
SOLVE on fresh backends."
  (flet ((side (sense)
           (let ((solution (solve (objective-problem problem sense expression)
                                  :backend (new-backend))))
             (ecase (solution-status solution)
               (:optimal (solution-objective solution))
               (:unbounded nil)
               (:infeasible (return-from bounds-by-solving (list nil nil :infeasible)))))))
    (list (side :minimize) (side :maximize) :bounds)))

(defun entailed-by-bounds-p (constraint lower upper status)
  "Whether the region, on which the left side of CONSTRAINT lies in [LOWER,
UPPER] (NIL: no bound), entails CONSTRAINT, whose right side is a number."
  (or (eq status :infeasible)
      (let ((bound (third constraint)))
        (and (ecase (first constraint)
               (<= (and upper (<= upper bound)))
               (>= (and lower (>= lower bound)))
               (= (and lower upper (= lower bound upper))))
             t))))

(defun larger-expressions (names)
  (list (first names)
        (list '+ (first names) (list '* -2 (second names)) (third names))
        (cons '+ (loop for name in names
                       for sign = 1 then (- sign)
                       collect (list '* sign name)))))

(defun expect-own-solves (problem)
  (dolist (expression (larger-expressions (problem-names problem)))
    (destructuring-bind (lower upper status) (bounds-by-solving problem expression)
      (ok (equal (bounds-of problem expression) (list lower upper status)))
      (dolist (constraint (candidate-constraints expression lower upper))
        (let ((evidence (expect-entailment
                         problem constraint
                         (entailed-by-bounds-p constraint lower upper status))))
          (when (eq status :infeasible)
            (ok (eq (first evidence) :infeasible))))))))

(deftest-parametrize larger-regions-12x16
    ((kind seed)
     :rows (loop for kind in '(:optimal :infeasible :unbounded)
                 append (loop for seed from 1 to 6 collect (list kind seed))))
  (expect-own-solves (constructed-problem kind seed 12 16)))

(deftest-parametrize larger-regions-20x24
    ((kind seed)
     :rows (loop for kind in '(:optimal :infeasible :unbounded)
                 append (loop for seed from 1 to 2 collect (list kind seed))))
  (expect-own-solves (constructed-problem kind seed 20 24)))

(deftest-parametrize larger-generated-regions
    ((seed) :rows (loop for seed from 1 to 16 collect (list seed)))
  (expect-own-solves (random-problem seed :variables 8 :constraints 10)))

;;; PROJECT: the protocol's elimination, asking this backend

(deftest-parametrize projections-worked-by-hand
    ((name variables form status)
     :rows '((thirds (x)
              (:problem :variables ((x :lower 0 :upper 1/2)) :constraints () :objective nil)
              :projected)
             (thirds (y x)
              (:problem :variables ((x :lower 0) (y :lower 0))
               :constraints ((<= (+ (* 1 x) (* 2 y)) 1) (<= (+ (* 2 x) (* 1 y)) 1))
               :objective nil)
              :projected)
             (segment (x)
              (:problem :variables ((x :lower 0 :upper 2)) :constraints () :objective nil)
              :projected)
             (segment (x y)
                      ;; x is the pivot: its range is said through y
                      (:problem :variables (x (y :lower 1 :upper 3))
                       :constraints ((= (+ (* 1 x) (* 1 y)) 3))
                       :objective nil)
                      :projected)
             (diamond (x y)
              (:problem :variables (x y)
               :constraints ((<= (+ (* -1 x) (* -1 y)) 0) (<= (+ (* -1 x) (* 1 y)) 2)
                             (<= (+ (* 1 x) (* -1 y)) 2) (<= (+ (* 1 x) (* 1 y)) 4))
               :objective nil)
              :projected)
             (diamond (y)
              (:problem :variables ((y :lower -1 :upper 3)) :constraints () :objective nil)
              :projected)
             (wedge (x z)
              (:problem :variables ((x :lower 0) z) :constraints () :objective nil)
              :projected)
             (corner (x y)
              (:problem :variables ((x :lower 0 :upper 0) (y :lower 0 :upper 0))
               :constraints () :objective nil)
              :projected)
             (cluttered (x)
              (:problem :variables ((x :lower -3 :upper 2)) :constraints () :objective nil)
              :projected)
             (halves (n b)
              (:problem :variables ((n :lower 0 :upper 3/2 :kind :integer)
                                    (b :lower 1/3 :upper 1 :kind :boolean))
               :constraints () :objective nil)
              :projected)
             (thirds ()
              (:problem :variables () :constraints () :objective nil)
              :projected)
             (crossed (x)
              (:problem :variables (x) :constraints ((<= 0 -1)) :objective nil)
              :infeasible)
             (never ()
              (:problem :variables () :constraints ((<= 0 -1)) :objective nil)
              :infeasible)))
  (let ((problem (region-fixture name)))
    (ok (equal (projection-of problem variables) (list form status)))
    (ok (equal (projection-of problem variables (reference)) (list form status)))))
