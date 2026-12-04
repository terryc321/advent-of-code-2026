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

;;;;;;;;;;;;;;;;;;;;;;;; PART TWO ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
#|

Rotated squares ? huh ?
(x,y) (x+4,y)
(x,y+4) (x+4,y+4)

X . . . X
. . . . .
. . . . .
. . . . .
X . . . X

let a = 3 , b = 1

(x,y) 
(x+a,y+b)  moved right 3 spaces down 1 space 
(x+a-b,y+b+a) moved left 1 space -b , down 3 spaces +a , 
(x+a-b-a,y+b+a-b)  or (x-b,y+a) 

for some point (x,y) and arbitrary a , b nonzero i guess 


|#

(defun iterate-over2 (arr)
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
                )))

          (loop for a from 1 to (- width 1) do 
            (loop for b from 1 to (- height 1) do               
              
              ;; check all four squares 
              (let ((x1 x)(y1 y)
                    (x2 (+ x a))(y2 (+ y b))
                    (x3 (- (+ x a) b))(y3 (+ y b a))
                    (x4 (- x b))(y4 (+ y a)))
                
                ;; (when (and (= x1 0)(= y1 0)
                ;;            (= x2 4)(= y2 0)
                ;;            (= x3 4)(= y3 4)
                ;;            (= x4 0)(= y4 4))


                (when (and (>= x1 0) (< x1 width)
                           (>= x2 0) (< x2 width)
                           (>= x3 0) (< x3 width)
                           (>= x4 0) (< x4 width)
                           (>= y1 0) (< y1 width) ;; width == height its all squares ?
                           (>= y2 0) (< y2 width)
                           (>= y3 0) (< y3 width)
                           (>= y4 0) (< y4 width)
                           ;; 
                           (char= #\# (aref arr x y))
                           (char= #\# (aref arr x2 y2))
                           (char= #\# (aref arr x3 y3))
                           (char= #\# (aref arr x4 y4)))
                  ;; found square trees 
                  (incf squares)
                  ))))))
      squares)))


(defun examples-b1 ()
  (mapcar #'iterate-over2 (break-file "../examples-b1.txt")))


(defun examples-b6 ()
  (mapcar #'iterate-over2 (break-file "../examples-b6.txt")))

(defun examples-b5 ()
  (mapcar #'iterate-over2 (break-file "../examples-b5.txt")))

(defun examples-b196 ()
  (mapcar #'iterate-over2 (break-file "../examples-b196.txt")))

;; accepted answer ! 1588
(defun part-two ()
  (mapcar #'iterate-over2 (break-file "../input.txt")))
;; FUN> (part-two)
;; (1588)







