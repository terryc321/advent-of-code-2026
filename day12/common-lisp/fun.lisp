

(defpackage :fun
  (:use :cl))

(in-package :fun)

;; (ql:quickload :uiop)
;; (ql:quickload :split-sequence)

;; (declaim (optimize (speed 3)(debug 0)(space 0)(safety 1)(compilation-speed 0)))

;; read input file 
(defun read-input (str)
  (with-open-file (stream str :direction :input)
    (let ((lines '()))
      (catch 'done
        (loop while t do 
          (let ((line (read-line stream nil nil)))
            (cond               
              (line (setq lines (cons line lines)))
              (t (throw 'done t))))))
      (reverse lines))))

(defparameter *in* (read-input "../input.txt"))
(defparameter *ex* (read-input "../example.txt"))

;; based on length of 1st letter string of the room - assuming rooms are all square
;;
;; assume we are given 18 character string length rooms (sa = 18)
;; 2 lines  {Room "x", ""} header
;; 18 lines of letter strings sa , 
;; 1 blank line , 
;; 18 lines of # . grid sa , 
;; 2 lines of blanks {footer}
;; formula len1 = (+ 2 sa 1 sa 2) 
;; formula len2 = simply drop footer 
(defun segregate (lines)
  (let* ((len (length lines))
         (sa (length (third lines)))
         (len1 (+ 2 sa 1 sa 2))
         (len2 (+ 2 sa 1 sa))
         (i 0)
         (sets '()))    
    (loop while (< i len) do 
      (setq sets (cons (subseq lines i (+ i len2)) sets))
      (incf i len1))
    (reverse sets)))
      

#|      
recursively expand ? huh . 

(segregate *in*)
(segregate *ex*)

how does this help us though if theres 10000s x 100000s of grids ?


|#
