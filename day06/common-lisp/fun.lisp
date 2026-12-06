

(defpackage :fun 
  (:use :cl))
(in-package :fun)

(ql:quickload :uiop)


;; uiop:read-file-string
(defun lines (name)
  (mapcar #'process-line (uiop:read-file-lines name)))

;; split based on dash 
;; split 2nd based on comma separated CSV values
(defun process-line (line) 
  (destructuring-bind (before after) (uiop:split-string line :separator "-")
    (let ((after2 (uiop:split-string after :separator ",")))
      (mapcar #'parse-integer (cons before after2)))))

;; sly -- ellided results 

