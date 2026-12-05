

(defpackage :fun 
  (:use :cl))
(in-package :fun)

(ql:quickload :uiop)

;; (defparameter *maximum-string-length* 8)

;; uiop:read-file-string
;; (defun lines (name)
;;   (uiop:read-file-lines name))

;; [*7] [*8] [bksp] [0->1] [1->9] [oct] [8] [/2] [9]

#|
screen initially displays 0 


(format nil "~o" 64)
(format nil "~o" 123)
(format nil "~o" 173)
 
treat display as a string then 
|#


;; [A]
(defun press-a (dis a)  (+ (* dis 10) a))

;; [*A]
(defun press-mult (dis a)  (* dis a))

;; [/A]
(defun press-div (dis a)  (multiple-value-bind (n rem) (floor dis a ) n))

(defun convert-char (ch a b)
  (let ((n (parse-integer (format nil "~a" ch))))
    (if (= n a) b n)))

(defun convert-num (xs)
  (let ((n 0))
    (loop for x in xs do 
          (setq n (+ (* n 10) x)))
    n))

;; [A->B]
(defun press-swap (dis a b) 
  (assert (and (>= a 0) (< a 10)))
  (assert (and (>= b 0) (< b 10)))
  (let ((s (format nil "~a" dis))
        (res nil))
    (loop for ch across s do 
          (let ((out (convert-char ch a b)))
            (setq res (cons out res))
            ;;(format t "ch = ~a : => ~a ~%" ch out)
            ))
    (setq res (reverse res))
    (convert-num res)))


;; [oct]
(defun press-oct (dis) (multiple-value-bind (n l) 
                           (parse-integer (format nil "~o" dis))
                         n))
;; [bksp] 
(defun press-bksp (dis) (multiple-value-bind (n l) 
                           (floor dis 10)
                         n))


;; at most three button presses - starting with 0 on the display
(defun recur (dis presses record choices)
  (cond
    ((> presses 3) nil)
    (t (funcall record dis) ;; record whats on display
       (loop for choice in choices do  ;; choice : dis -> dis 
             (recur (funcall choice dis) (+ presses 1) record choices)))))


;; [9] [*9] [/2] [1->9] [oct] [bksp]
(defun microwave (choices)
    (let ((hash (make-hash-table)))
      (let ((presses 0)
            (dis 0)
            (record (lambda (dis)  (setf (gethash dis hash) t))))
      ;; (format t "record => ~a~%" record)
      ;; (funcall record 123)
      (recur dis presses record choices)
      ;; 
      (let ((sorted nil))
        (maphash (lambda (key val) 
                   (setq sorted (cons key sorted))) hash)
        (let ((sorted2 (sort sorted #'<)))
          (format t "sorted => ~a~%" sorted2)
          (apply #'+ sorted2))))))



(defun example ()
  (labels ((f1 (dis) (press-a dis 9))
           (f2 (dis) (press-mult dis 9))
           (f3 (dis) (press-div dis 2))
           (f4 (dis) (press-swap dis 1 9))
           (f5 (dis) (press-oct dis))
           (f6 (dis) (press-bksp dis)))
    (let ((choices (list #'f1 #'f2 #'f3 #'f4 #'f5 #'f6)))
      (microwave choices))))
           

;;[*7] [*8] [bksp] [0->1] [1->9] [oct] [8] [/2] [9]
(defun part1 ()
  (labels ((f1 (dis) (press-mult dis 7))
           (f2 (dis) (press-mult dis 8))
           (f2b (dis) (press-bksp dis))
           (f3 (dis) (press-swap dis 0 1))
           (f4 (dis) (press-swap dis 1 9))
           (f5 (dis) (press-oct dis))
           (f6 (dis) (press-a dis 8))
           (f7 (dis) (press-div dis 2))
           (f8 (dis) (press-a dis 9))
           )
    (let ((choices (list #'f1 #'f2 #'f2b #'f3 #'f4 #'f5 #'f6 #'f7 #'f8)))
      (microwave choices))))

;;(part1) 
;; sorted => (0 1 2 3 4 5 6 7 8 9 10 11 12 13 18 19 22 23 28 31 32 36 44 48 49 56
;;            63 64 70 72 77 78 79 80 88 89 90 98 99 100 108 109 110 118 119 126
;;            130 131 133 142 143 144 152 188 189 198 199 392 441 448 504 512 568
;;            569 576 616 623 638 639 648 649 686 693 704 712 728 729 784 792 888
;;            889 898 899 988 989 998 999)
;; 25282 ... accepted answer
           


;; (press-div (press-div 118 7) 7)
;; (press-mult (press-a (press-a 0 4) 5) 3)
;; (press-mult 3 4)
;; ===================== microwave 2 =============================

;; if display has more than 4 characters its too large for the microwave to show 
(defun display-too-large-p (dis)
  (let ((s (format nil "~a" dis)))
    (> (length s) 4)))


;; at most three button presses - starting with 0 on the display
(defun recur2 (dis presses record choices)
  (cond
    ((display-too-large-p dis) nil) ;; base case 
    (t (funcall record dis) ;; record whats on display
       (loop for choice in choices do  ;; choice : dis -> dis 
             (recur2 (funcall choice dis) (+ presses 1) record choices)))))


;; [9] [*9] [/2] [1->9] [oct] [bksp]
(defun microwave2 (choices)
    (let ((hash (make-hash-table)))
      (let ((presses 0)
            (dis 0)
            (record (let ((total 0))
                      (lambda (dis) 
                        ;; is this already in hash table 
                        (if (gethash dis hash) 
                            nil ;; key exists
                            (progn 
                              (setq total (+ total dis))
                              (setf (gethash dis hash) t)
                              (format t "found ~a : new run total ~a ~%" dis total)
                              ))))))
      ;; (format t "record => ~a~%" record)
      ;; (funcall record 123)
      (recur2 dis presses record choices))))
      
      
(defun example2 ()
  (labels ((f1 (dis) (press-a dis 9))
           (f2 (dis) (press-mult dis 9))
           (f3 (dis) (press-div dis 2))
           (f4 (dis) (press-swap dis 1 9))
           (f5 (dis) (press-oct dis))
           (f6 (dis) (press-bksp dis)))
    (let ((choices (list #'f1 #'f2 #'f3 #'f4 #'f5 #'f6)))
      (microwave2 choices))))
           

;;[*7] [*8] [bksp] [0->1] [1->9] [oct] [8] [/2] [9]
(defun part2 ()
  (labels ((f1 (dis) (press-mult dis 7))
           (f2 (dis) (press-mult dis 8))
           (f2b (dis) (press-bksp dis))
           (f3 (dis) (press-swap dis 0 1))
           (f4 (dis) (press-swap dis 1 9))
           (f5 (dis) (press-oct dis))
           (f6 (dis) (press-a dis 8))
           (f7 (dis) (press-div dis 2))
           (f8 (dis) (press-a dis 9))
           )
    (let ((choices (list #'f1 #'f2 #'f2b #'f3 #'f4 #'f5 #'f6 #'f7 #'f8)))
      (microwave2 choices))))
           
;; control stack exhausted oops - do we need to do a breadth first search 
;; initial lists of display is zero ( 0 ) 
;; take 0 , apply all transformations and reach a  number of different states 
;; record 0 as having been exhausted , so if we see it again , we do not 
;; todo list wherever we reached from 0 
;; 

;; (cond
;;   ((display-too-large-p dis) nil) ;; base case 
;;   (t (funcall record dis) ;; record whats on display

;; since only six choices , the reachable list will only be about six in length 
(defun reachable (dis choices)
  (let ((reach nil))
    (loop for choice in choices do  ;; choice : dis -> dis 
          (let ((out (funcall choice dis)))
            (when (not (display-too-large-p out))
              (when (not (member out reach))
                (setq reach (cons out reach))))))
    reach))

;; limitations -- not sure on the tests hashtable , so if more complicated datatype not
;; confident could put it into a hash table
(defun microwave3 (choices)
    (let ((todo nil)
          (used (make-hash-table)))
      ;; populate todo with initial display 0 
      (setq todo (list 0))
      ;; for all those in the todo list - take one item - remove it from the todo list 
      ;; find all reachable states 
      ;; of those reachable states which of those are not used (exhausted) already
      (loop while (not (null todo)) do 
            (let ((top (car todo)))
              (setq todo (cdr todo))
              (if (gethash top used)
                  nil ;; this is already exhausted
                  (progn ;; we proceed to explore {top}
                    (setf (gethash top used) t) ;; mark as exhausted
                    (let ((reach (reachable top choices)))
                      (loop for r in reach do ;; for all those - display ok less than 4 chars
                            (if (gethash r used) ;; if that display already used up - ignore
                                nil ;; already exhausted
                                (progn ;; found new state - may be duplicated in the todo
                                  (setq todo (cons r todo))))))))))
      (format t "we have exhausted all possibilities~%")
      (let ((total 0))
        (maphash (lambda (k v) 
                   (setq total (+ total k)))
                   ;;(format t "num ~a : tot ~a ~%" k total))
                 used)
        total)))
                
            
(defun example3 ()
  (labels ((f1 (dis) (press-a dis 9))
           (f2 (dis) (press-mult dis 9))
           (f3 (dis) (press-div dis 2))
           (f4 (dis) (press-swap dis 1 9))
           (f5 (dis) (press-oct dis))
           (f6 (dis) (press-bksp dis)))
    (let ((choices (list #'f1 #'f2 #'f3 #'f4 #'f5 #'f6)))
      (microwave3 choices))))


(defun part2b ()
  (labels ((f1 (dis) (press-mult dis 7))
           (f2 (dis) (press-mult dis 8))
           (f2b (dis) (press-bksp dis))
           (f3 (dis) (press-swap dis 0 1))
           (f4 (dis) (press-swap dis 1 9))
           (f5 (dis) (press-oct dis))
           (f6 (dis) (press-a dis 8))
           (f7 (dis) (press-div dis 2))
           (f8 (dis) (press-a dis 9))
           )
    (let ((choices (list #'f1 #'f2 #'f2b #'f3 #'f4 #'f5 #'f6 #'f7 #'f8)))
      (microwave3 choices))))
;; (part2b)
;; num 8238 : tot 43073856 
;; num 3438 : tot 43077294 
;; num 6556 : tot 43083850  ..... answer accepted !!! 
;; NIL



;; ;;(make-hash-table :test '=)
;; FUN> (time (part2b))
;; we have exhausted all possibilities
;; Evaluation took:
;;   0.018 seconds of real time
;;   0.017830 seconds of total run time (0.017830 user, 0.000000 system)
;;   100.00% CPU
;;   66,005,498 processor cycles
;;   9,783,584 bytes consed
;;   
;; 43083850
;; FUN> (time (part1))
;; sorted => (0 1 2 3 4 5 6 7 8 9 10 11 12 13 18 19 22 23 28 31 32 36 44 48 49 56
;;            63 64 70 72 77 78 79 80 88 89 90 98 99 100 108 109 110 118 119 126
;;            130 131 133 142 143 144 152 188 189 198 199 392 441 448 504 512 568
;;            569 576 616 623 638 639 648 649 686 693 704 712 728 729 784 792 888
;;            889 898 899 988 989 998 999)
;; Evaluation took:
;;   0.001 seconds of real time
;;   0.000857 seconds of total run time (0.000857 user, 0.000000 system)
;;   100.00% CPU
;;   3,187,770 processor cycles
;;   262,096 bytes consed
;;   
;; 25282

;; does not take very long
;; could we perhaps simulate execution and figure out how many operations we were doing
;; have a different algorithm ?
;; it doesnt take very long anyways


