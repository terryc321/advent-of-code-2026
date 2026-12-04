(defpackage :fun 
  (:use :cl))
(in-package :fun)

(ql:quickload :uiop)


(defun words (name)
  (let ((file (uiop:read-file-string name)))
    (remove #\newline file)))


(defun contains-only-trees-or-ground (s)
  (catch 'done
    (loop for ch across s do 
      (cond 
        ((or (char= ch #\#) (char= ch #\.)) t)
        (t (throw 'done nil))))
    t))


;; we replace any non-identified line with empty line 
;; use empty line to split file into recognised blocks
(defun get-lines (name)
  (with-open-file (stream name)
    (let ((lines nil))
      (catch 'no-more-lines
        (loop while t do           
          (let ((line (read-line stream nil 'eof)))
            (cond
              ((eq line 'eof) (throw 'no-more-lines t))
              (t 
               (cond 
                 ((contains-only-trees-or-ground line) 
                  (setq lines (cons line lines)))
                 (t (setq lines (cons "" lines)))))))))
      (reverse lines))))

(defun break-file (name)
  (let ((lines (get-lines name))
        (blocks nil)
        (block nil))
    (loop for line in lines do 
      (cond
        ((and (string= line "") (null block)) nil)
        ((string= line "") (setq blocks (append blocks (list block)))
                           (setq block nil))
        (t (setq block (append block (list line))))))
    (mapcar #'make-grid blocks)))


(defun all-strings-same-length (xs)
  (apply #'= (mapcar (function length) xs)))

;; given a list of strings - how convert it to a NxN grid 
;; convert it to a 2x2 grid ?
(defun make-grid (xs)
  (let* ((width (length (car xs)))
         (height (length xs))
         (arr (make-array (list width height) :initial-element #\.))
         (x -1)
         (y -1))
    (loop for str in xs do 
      (incf y)
      (setq x -1)
      ;; (format t "str = (~a)~%" str)
      (loop for ch across str do 
        (incf x)
        ;; (format t "ch = (~a)~%" ch)
        (setf (aref arr x y) ch)
            ))
    arr))


(defun show-grid (arr)
  (destructuring-bind (width height) (array-dimensions arr)
    (loop for y from 0 to (- height 1) do 
      (format t "~%")
      (loop for x from 0 to (- width 1) do 
        (let ((ch (aref arr x y)))
          (format t "~a" ch))))
    (format t "~%")))

;; iterate over top corner 0,0 to (- width 1),(- height 1)
;; what is the largest width height can be ? width , height 
;; what is the smallest width height can be 1 
(defun iterate-over (arr)
  (destructuring-bind (width height) (array-dimensions arr)
    (let ((squares 0))
      (loop for y from 0 to (- height 1) do 
        (loop for x from 0 to (- width 1) do 
          ;; x,y is the top left corner
          ;; 
          (loop for size from width downto 1 do 
            (let ((x2 (+ x size))
                  (y2 (+ y size)))
              ;; check all four squares 
              (when (and (< x width) (< y height)
                         (< x2 width) (< y2 height)
                         (char= #\# (aref arr x y))
                         (char= #\# (aref arr x2 y))
                         (char=  #\# (aref arr x y2))
                         (char=  #\# (aref arr x2 y2)))
                ;; found square trees 
                (incf squares)
                )))))
      squares)))



(defun examples ()
  (mapcar #'iterate-over (break-file "../examples.txt")))

(defun examples2 ()
  (mapcar #'iterate-over (break-file "../examples2.txt")))

(defun examples5 ()
  (mapcar #'iterate-over (break-file "../examples5.txt")))

(defun examples30 ()
  (mapcar #'iterate-over (break-file "../examples30.txt")))

              
(defun part-one ()
  (mapcar #'iterate-over (break-file "../input.txt")))

;; FUN> (examples30)
;; (30)
;; FUN> (examples5)
;; (5)
;; FUN> (examples2)
;; (2 2 2 2)
;; FUN> (examples)
;; (1 1 1 1)
;; FUN> (part-one)
;; (357)  ;; accepted answer !


    



#|
how do we read in two dimensional grid data ?
;;(words "../input.txt")

2d grid if we know width and height , we could scan for ever increasing square sizes 
left to right , top to bottom ?

check grid is square
check we only read in #\# and #\. characters , newlines ?

how do we split input correctly ?

smallest square
(1,1)(2,1)
(1,2)(2,2) 

top left 
(x,y) (x+width,y)
(x,y+height) (x+width, y+height)

where height runs from 1 upwards until out of bounds of 
do we return some sort of datum value to indicate NOT valid square ? 
then finish the loop ?

|#






