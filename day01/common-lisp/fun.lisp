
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

(defun read-nums (name)
  (let ((file (uiop:read-file-lines name)))
    (mapcar (lambda (s) (parse-integer s :radix 10)) file)))

;;(read-nums "../example01.txt")
(defun three (name operator)
  (let ((*hash* (make-hash-table :test #'eql)))
    (let ((nums (read-nums name)))
      (loop for n in nums do 
            (cond
              ((gethash n *hash*) ;; key exists
               (let ((count (gethash n *hash*)))
                 (setf (gethash n *hash*) (+ 1 count))
                 (format t "setting ~a => ~a ~%" n count)
                 ))
              (t 
               (format t "setting ~a => ~a ~%" n 1)
               (setf (gethash n *hash*) 1))))
      (format t "hash = ~a~%" *hash*)
      (let ((key-vals nil))
        (maphash #'(lambda (k v) (setq key-vals (cons (list k v) key-vals))) *hash*)
        (format t "key vals ~a~%" key-vals)
        (let ((sorted (sort key-vals operator :key #'cadr)))
          (let ((vals (list (first (first sorted))
                            (first (second sorted))
                            (first (third sorted)))))
            (format t "top vals ~a~%" vals)
            (apply '* vals)))))))


(defun demo1 ()
  (three "../example01.txt" #'>))

(defun part1 ()
  (three "../input.txt" #'>))

;; flip operator 
(defun demo2 ()
  (three "../example01.txt" #'<))

(defun part2 ()
  (three "../input.txt" #'<))



