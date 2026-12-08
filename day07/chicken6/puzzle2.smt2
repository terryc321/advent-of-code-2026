(set-logic QF_LIA)

(declare-const Ax Int)
(declare-const Ay Int)
(declare-const Bx Int)
(declare-const By Int)

; Grid bounds: 0 <= x < 10, 0 <= y < 10
(assert (and (>= Ax 0) (< Ax 10)))
(assert (and (>= Ay 0) (< Ay 10)))
(assert (and (>= Bx 0) (< Bx 10)))
(assert (and (>= By 0) (< By 10)))

; Example constraint: B is 3 units right and 1 unit down from A
(assert (= Bx (+ Ax 3)))
(assert (= By (- Ay 1)))

; Example constraint: A and B cannot occupy the same cell
(assert (not (and (= Ax Bx) (= Ay By))))

; Helper for absolute value (useful for Manhattan distance)
(define-fun abs ((x Int)) Int
  (ite (< x 0) (- x) x))

; Example constraint: Manhattan distance from origin (0,0) to B is 8
(assert (= (+ (abs Bx) (abs By)) 8))

(check-sat)
(get-value (Ax Ay Bx By))

