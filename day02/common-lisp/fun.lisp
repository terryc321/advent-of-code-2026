
#|
 commonest
 hash , each entry increment count , iterate through keys values , sort by values - actual count observed
 tkae highest three and multiply them together

from a discovery ppoint of view , solutions , its completely intractible unless printfs everywhere
no debugger , no interaction , 


|#

(defpackage :fun 
  (:use :cl))
(in-package :fun)

(ql:quickload :uiop)

(defun words (name)
  (let ((file (uiop:read-file-string name)))
    (remove #\newline file)))

#|
 cycle 
 r -> o -> y -> g -> b -> v 
 red orange yellow green blue violet -> back to red again

|#
;; didnt work , not as sophisticated to traverse an infinite list 
;; (defun make-roy ()
;;   (let* ((roy (list 'r 'o 'y 'g 'b 'v))
;;          (ptr roy))
;;     (setf (cdr (cdr (cddddr roy))) roy)
;;     (lambda (op &rest args)
;;       (cond
;;         ((eq op 'get) (car ptr))
;;         ((eq op 'next) (setq ptr (cdr ptr)))
;;         (t (format t "not understood~%"))))))


(defun make-roy ()
  (let ((n 1))
    (lambda (op)
      (cond
        ((eq op 'get) (cond
                        ((= n 1) #\r)
                        ((= n 2) #\o)
                        ((= n 3) #\y)
                        ((= n 4) #\g)
                        ((= n 5) #\b)
                        ((= n 6) #\v)
                        (t (error "internal error"))))
        ((eq op 'next) (incf n)
         (when (> n 6)
           (setq n 1)))
        (t (error "unrecognised thing"))))))

;; (setq r (make-roy))
;; (funcall r 'get)
;; (funcall r 'next)

(defun instructions (str)
  (let ((roy (make-roy))
        (count 0))
    (loop for ch across str do 
          (let ((subtot 0))
            (funcall roy 'next)
            (incf subtot)
            (loop while (not (char= (funcall roy 'get) ch)) do
                  (funcall roy 'next)
                  (incf subtot))
            (incf count subtot)
            (format t "letter ~a => ~a : ~a ~%" ch subtot count)))
    count))
           
;; (instructions "obbvb") 
;; (instructions "roygbv") ;; 11
;; (instructions "vbgyor") ;; 30
;; (instructions "vvvvvv") ;; 35

;; A robot with program  would travel a total distance of 11.
;; A robot with program vbgyor would travel a total distance of 30.
;; A robot with program vvvvvv would travel a total distance of 35.

(defun part1 ()
  (instructions (words "../input.txt")))

;; 3362 answer accepted





;; ;;(read-nums "../example01.txt")
;; (defun three (name operator)
;;   (let ((*hash* (make-hash-table :test #'eql)))
;;     (let ((nums (read-nums name)))
;;       (loop for n in nums do 
;;             (cond
;;               ((gethash n *hash*) ;; key exists
;;                (let ((count (gethash n *hash*)))
;;                  (setf (gethash n *hash*) (+ 1 count))
;;                  (format t "setting ~a => ~a ~%" n count)
;;                  ))
;;               (t 
;;                (format t "setting ~a => ~a ~%" n 1)
;;                (setf (gethash n *hash*) 1))))
;;       (format t "hash = ~a~%" *hash*)
;;       (let ((key-vals nil))
;;         (maphash #'(lambda (k v) (setq key-vals (cons (list k v) key-vals))) *hash*)
;;         (format t "key vals ~a~%" key-vals)
;;         (let ((sorted (sort key-vals operator :key #'cadr)))
;;           (let ((vals (list (first (first sorted))
;;                             (first (second sorted))
;;                             (first (third sorted)))))
;;             (apply '* vals)))))))
;; 
;; 
;; (defun demo1 ()
;;   (three "../example01.txt" #'>))
;; 
;; (defun part1 ()
;;   (three "../input.txt" #'>))
;; 
;; ;; flip operator 
;; (defun demo2 ()
;;   (three "../example01.txt" #'<))
;; 
;; (defun part2 ()
;;   (three "../input.txt" #'<))



