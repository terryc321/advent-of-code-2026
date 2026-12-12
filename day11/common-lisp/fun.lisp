

(defpackage :fun
  (:use :cl))

(in-package :fun)

(ql:quickload :uiop)
(ql:quickload :split-sequence)

(declaim (optimize (speed 3)(debug 0)(space 0)(safety 1)(compilation-speed 0)))

;; drop acc = 
(defun splits (str)
  (cddr 
   (split-sequence:split-sequence #\space str)))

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
      (mapcar #'fix (mapcar #'splits (reverse lines))))))

(defun sign-of (str)
  (cond 
    ((string= str "+") '+)
    ((string= str "-") '-)
    (t (error "sign-of"))))

(defun greater-or-less (str)
  (cond 
    ((string= str "<") '<)
    ((string= str ">") '>)
    (t (error "greater-or-less"))))


(defun acc-or-number (str)
  (cond 
    ((string= str "acc") 'acc)
    (t (parse-integer str :junk-allowed nil))))
    

(defun fix (parts)
  (cond 
    ((= (length parts) 3) (fix3 parts))
    ((= (length parts) 7) (fix7 parts))
    (t (error "fix"))))

(defun fix3 (parts)
  (destructuring-bind (a b c) parts 
    (let* ((p1 (acc-or-number a))
           (p2 (sign-of b))
           (p3 (acc-or-number c)))
      `(setq acc (,p2 ,p1 ,p3)))))




(defun fix7 (parts)
  (destructuring-bind (a b c d e f g) parts 
    (assert (string= e "acc"))
    (assert (string= d "if"))
    (let* ((p1 (acc-or-number a))
           (p2 (sign-of b))
           (p3 (acc-or-number c))
           (p4 (greater-or-less f))
           (p5 (acc-or-number g)))
      `(if (,p4 acc ,p5) (setq acc (,p2 ,p1 ,p3)) nil))))

  
;; ("-224623973462798" "-" "acc" "if" "acc" "<"  "-112359244743825")
;;       a             b    c     d     e     f     g  
;;  e is always "acc" 



(defparameter *in* (read-input "../input.txt"))
(defparameter *ex* (read-input "../example.txt"))

(defun explore () 
  (loop for x in *in* do 
    (format t "len ~a : ~a~%" (length x) x)))

(eval `(defun fin (acc) ,@*in*))
;; we can see the definition using 
;; (function-lambda-expression #'fin) 

(eval `(defun fex (acc) ,@*ex*))

;; check should give 3545
(defun check1 ()
  (fex 2026))

(defun part1 ()
  (fin 2026))

#|

(defun fin (acc)
 
acc = "acc"
acc = 123
acc = -123

acc = AN +- AN { if acc <> N }? 
 0  1  2 3   4   5   6   7 8 

|#


;; how many produce item 2026 ?? 
;; can be negative 
(defun walk ()
  (let* ((fn #'fin)
         (founds '())
         (target 2026)
         (total 0)
         (iter-lim 1000000)
         (iter iter-lim))
    (loop for i from 1 do 
      (let* ((n1 i)
             (n2 (- i))
             (out1 (funcall fn n1))
             (out2 (funcall fn n2)))
        (when (= out1 target)           
          ;;(setq founds (cons n1 founds))
          (incf total)
          ;;(format t "found ~a : ~a ~%" n1 total)
          )
        (when (= out2 target) 
          ;;(setq founds (cons n2 founds))
          (incf total)
          ;;(format t "found ~a : ~a ~%" n2 total)          
          )
        (decf iter)
        (when (zerop iter)
          (format t "found so far ~a~%" total)
          (setq iter iter-lim))))))

        

