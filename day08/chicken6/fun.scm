
;; aoc2026 day08 

;; chicken-6 
;; (import chicken
(import (chicken process-context))
;; Get the current working directory (returns a string)
;;(current-directory)
;;(change-directory "day07/chicken6")
(import (scheme file))
(import (chicken base))
(import (srfi-132))
;;(import (srfi-95)) ;; no srfi-95

(import (chicken io)) ;; ??
(import (chicken format)) ;; format 
(import (srfi 1)) ;; first second 
(import (srfi 13))  ;; ??
(import (chicken string)) ;; string-split
(import (chicken pretty-print))
(import (matchable)) ;; match 
(import (chicken base)) ;; asserts
(import (scheme base))

;; ===== part one ======

#|
Seed: snfmqphd
Password start: 1679
Password length: 16


step 1 is the seed itself "snfmqphd"

On each step N (starting with N=1), find the N letters that start from the Nth letter in the string,
step1 
copy those letters in the reverse order to the end of the string.

So, step 1 would use just the first letter of the string, 

step 2 would use the 2 letters starting with the 2nd letter in the string,

step 3 would use the 3 letters starting with the 3rd letter in the string, and so on.



|#

;; (define seed "snfmqphd")
;; (define password-start 1679)
;; (define password-length 16)
;; (define step1 seed)

;; nth character , zero based the nth character becomes index n - 1 
;; 
(define (cut str n)
  (substring str (- n 1) (+ (- n 1) n)))
 ; => "cde"
(cut "abcdef" 3)

(define (password str start len)
  (cond 
   ((> (string-length str) (+ start len 10))
    (substring str (- start 1) (+ (- start 1) len)))
   (#t #f)))


(define (test seed start len)
  (let ()
    (call/cc (lambda (exit)
               (letrec ((foo (lambda (str n) 
                               (let ((pass (password str start len)))
                               (cond 
                                (pass (exit pass))
                                (#t 
                                 (let ((sub (cut str n)))
                                   ;; (format #t "str => ~a~%cut => ~a~%~%" str sub)
                                   (foo (string-append str (string-reverse sub)) (+ n 1)))))))))
                 (foo seed 1))))))
        
(define (test1)
  (let* ((seed "abcde") (start 60) (len 8)) 
    (test seed start len)))


;; (define seed "snfmqphd")
;; (define password-start 1679)
;; (define password-length 16)

(define (test2)
  (let* ((seed "snfmqphd") (password-start 1679) (password-length 16)) 
    (test seed password-start password-length)))


(define part1 test2)
;; (part1)
;; "fhpqmsdhpqnfqmfh" ... answer accepted 

;; ===== part two ======
;; huh
;; 
;; You need to add 100000000000000 to the "Password start" value.
;; 1 followed by 14 zeros ??
;;
;; 100 + 1679 ??
;; 1000 
;; 10000 
;; 100000 

(define (test3 start)
  (let* ((seed "snfmqphd") (password-start start) (password-length 16))
    (test seed password-start password-length)))


;; stumped !!
