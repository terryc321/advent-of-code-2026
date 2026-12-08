; Set the logic to Quantifier-Free Linear Integer Arithmetic
(set-logic QF_LIA)

; Declare the integer coordinates for A
(declare-const Ax Int)
(declare-const Ay Int)

; Assert that A is at position (3, 2)
(assert (= Ax 3))
(assert (= Ay 2))

; Solve and print the resulting values
(check-sat)
(get-value (Ax Ay))

