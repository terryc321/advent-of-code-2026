(set-logic QF_LIA)

(declare-const Ax Int)
(declare-const Ay Int)
(declare-const Bx Int)
(declare-const By Int)
(declare-const Cx Int)
(declare-const Cy Int)

; Reusable helper: point A is exact midpoint of B and C
(define-fun midpoint ((ax Int) (ay Int)
                      (bx Int) (by Int)
                      (cx Int) (cy Int)) Bool
  (and (= (* 2 ax) (+ bx cx))
       (= (* 2 ay) (+ by cy))))

; Example: B=(1, 0), C=(5, 4) -> A=(3, 2)
(assert (= Bx 1))
(assert (= By 0))
(assert (= Cx 5))
(assert (= Cy 4))
(assert (midpoint Ax Ay Bx By Cx Cy))

(check-sat)
(get-value (Ax Ay))

