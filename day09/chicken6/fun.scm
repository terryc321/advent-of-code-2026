
;; chicken 6 scheme
(import scheme)
(import (scheme base))
(import (chicken process-context))
(import (chicken io))
(import srfi-63)
(import record-variants)
(import (chicken format))
;;(current-directory)
;;(change-directory "day09/chicken6")

(define width 140)
(define height 140)
(define arr (make-array #() 141 141))
(define vis (make-array #() 141 141))

;; (array-dimensions arr)
;; (array-ref arr 1 1)
;; (array-ref arr 0 0)
;; (array-ref arr 3 5)
;; (array-ref arr 140 140)

;; clear visited grid
(define (clear-visited)
  (letrec ((foo (lambda (x y)
                  (cond 
                   ((> y 140) #f)
                   ((> x 140) (foo 0 (+ y 1)))
                   (#t (array-set! vis #f x y)
                       (foo (+ x 1) y))))))
    (foo 0 0)))


(define (fill-grid str y)
  (letrec ((foo (lambda (x)
                  (cond 
                   ((> x 140) #f)
                   (#t (let ((ch (string-ref str (- x 1))))
                         (array-set! arr ch x y)
                         (foo (+ 1 x))))))))
    (foo 1)))

(define (read-grid)
  (with-input-from-file "../solution1.txt" 
    (lambda ()
      (read-140-lines 1 140))))

(define (read-140-lines n lim)
  (cond
   ((> n lim) #f)
   (#t
    (let ((line (read-line)))
      (format #t "~a~%" line)
      (fill-grid line n)
      (read-140-lines (+ n 1) lim)))))
    
  
(define (show-grid)
  (letrec ((foo (lambda (x y)
                  (cond 
                   ((> y 140) #f)
                   ((> x 140) 
                    (format #t "~%")
                    (foo 1 (+ y 1)))
                   (#t (let ((ch (array-ref arr x y)))
                         (format #t "~a" ch)
                         (foo (+ x 1) y)))))))
    (foo 1 1)))
  
(define (show-visited)
  (letrec ((foo (lambda (x y)
                  (cond 
                   ((> y 140) #f)
                   ((> x 140) 
                    (format #t "~%")
                    (foo 1 (+ y 1)))
                   (#t (let ((ch (array-ref vis x y)))
                         (cond 
                          (ch (format #t "X"))
                          (#t (format #t ".")))
                         (foo (+ x 1) y)))))))
    (foo 1 1)))


;; 
(clear-visited)
(read-grid)

#|
 on board is (1,1) to (140,140) 
choices # 
          - | 
          J L 
          7 F

should i fill visited with where there are # walls in 
partially solved grid ?

what is a loop 

say i colour each reachable from a position 
starting at (1,1) these are coloured 1 
if end at "." square - endpoint 

presume that each reachable sequence should have 2 distinct 
endpoints - two different squares "." 

otherwise it would be a predefined loop 

in this sequence there is only one shared endpoint 
F-7
L-?  

then ? must be J in which case it is an enclosed loop and 
entire board is not solvable

Here 
F-.
.-.






|#

