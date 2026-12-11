#|
 aoc 2026 day 09 

puzzle tricky , theres lot of rules that could be used.



GRID ! 
(parse "../input.txt")
the grid is 1,1 to 140,140 based 
uses common lisp 2d aref usually zero based but we 
have padded out array empty 0th 
every 0th entry of each line is dummy #\. character

we access grid x y using common lisp aref (aref grid X Y) 
set element in grid at x y using (setf (aref grid x y) *value*)


(sb-ext:restrict-compiler-policy 'debug 3 3)
(sb-ext:restrict-compiler-policy 'safety 3 3)
|#

(defpackage :fun 
  (:use :cl))

;; (declaim (optimize (speed 3)(safety 0)(debug 0)(space 0)))
(declaim (optimize (speed 0)(safety 0)(debug 3)(space 0)))


(in-package :fun)

;;; parsing phase

;; each line should be same length
;; read-line chomps newline i presume
;; (parse-file "../../input.txt")
(defun parse-file (filename)
  (with-open-file (stream filename :direction :input)
    (let ((lines '()))
      (catch 'foo
	(loop while t do
	  (let ((line (read-line stream nil 'eof)))
	    (cond
	      ((eq line 'eof) (throw 'foo t))
	      (t (setq lines (cons line lines)))))))
      (setq lines (reverse lines))
      lines)))


;; plain square grid
(defun parse-lines (lines)
  (let* ((width (length (car lines)))
	 (height (length lines))
	 (x 0)
	 (y 0)
	 (grid (make-array (list (+ width 1)(+ height 1)) :initial-element #\.)))    
    (dolist (line lines)
      (incf y)
      (setq x 0)
      (let ((len (length line)))
	;; each line has same length
	(assert (= len width))
	(loop for ch in (coerce line 'list) do
	  (incf x)
	  ;;(assert (or (char= ch #\.)(char= ch #\#)))
	  (setf (aref grid x y) ch))))
    grid))

(defun parse (filename)
  (parse-lines (parse-file filename)))

(defun test-parse ()
  (let ((lines (parse-file "../../input.txt")))
    (format t "lines => ~a~%" lines)
    (parse-lines lines)))

(defun grid-width (grid)
  (destructuring-bind (width height) (array-dimensions grid)
    (- width 1)))

(defun grid-height (grid)
  (destructuring-bind (width height) (array-dimensions grid)
    (- height 1)))

(defun grid-dimensions (grid)
  (destructuring-bind (width height) (array-dimensions grid)
    (list (- width 1)(- height 1))))

(defun show-textgrid (grid)
  (let ((width (grid-width grid))
	(height (grid-height grid)))
    (loop for y from 1 to height do
      (format t "~%")
      (loop for x from 1 to width do
	(let ((ch (aref grid x y)))
	  (format t "~a" ch))))
    (format t "~%")))

;; theres no grid - just a 2d array 
(defparameter *in* (parse "../input.txt"))
(defparameter *ex* (parse "../example.txt"))
(defparameter *ex2* (parse "../example2.txt"))




;; i think the aref is 

(defun show-line(grid y)
  (let ((width (grid-width grid))
	(height (grid-height grid)))
    (loop for x from 0 to width do 
      (let ((ch (aref grid x y)))
        (format t "~a" ch)))
    (format t "~%")))

;; =================================================


#|

whats the puzzle ?

fill something in ? 
F 7
L J
connects corner pieces together 

no T style connections 
 - connecting trace 
 # obstruction -- no trace here


|#

(defun onboard-p(grid x y)
  (let ((width (grid-width grid))
	(height (grid-height grid)))
    (and (>= x 1) (<= x width)
         (>= y 1) (<= y height))))
  

(defun count-damaged-traces (grid) 
  (let ((width (grid-width grid))
	(height (grid-height grid))
        (total 0))    
    (loop for x from 1 to width do 
      (loop for y from 1 to height do 
        (let ((ch (aref grid x y)))
          (when (char= ch #\.)
            (incf total)))))
    total))

;; ======================================

(defun place-corners (grid)
  (let ((width (grid-width grid))
	(height (grid-height grid)))
    (declare (type fixnum width height))
    ;; place corners directly
    (setf (aref grid 1 1) #\F)
    (setf (aref grid width 1) #\7)
    (setf (aref grid 1 height) #\L)
    (setf (aref grid width height) #\J) 
    ))

;; =======================================

(defun topline-obstacle-right (grid) 
  (let ((width (grid-width grid))
	(height (grid-height grid)))
    ;; horizontal scans topline
    (loop for x from 1 to width do 
      (let ((y 1))
        (let ((ch (aref grid x y))
              (ch2 (if (and (not (= (+ x 1) width)) (onboard-p grid (+ x 1) y)) 
                       (aref grid (+ x 1) y) 
                       #\#)))
          (when (and (char= ch #\#)
                     (char= ch2 #\.))
            (format t "placed F at ~a ~a ~%" (+ x 1) y)
            (setf (aref grid (+ x 1) y) #\F)))))))


(defun topline-obstacle-left (grid) 
  (let ((width (grid-width grid))
	(height (grid-height grid)))
    ;; horizontal scans topline
    (loop for x from 1 to width do 
      (let ((y 1))
        (let ((ch (aref grid x y))
              (ch2 (if (and (not (= x 1)) (onboard-p grid (- x 1) y)) 
                       (aref grid (- x 1) y) 
                       #\#)))
          (when (and (char= ch #\#)
                     (char= ch2 #\.))
            (format t "placed 7 at ~a ~a ~%" (- x 1) y)
            (setf (aref grid (- x 1) y) #\7)))))))

;; ================= 


(defun botline-obstacle-right (grid) 
  (let ((width (grid-width grid))
	(height (grid-height grid)))
    ;; horizontal scans topline
    (loop for x from 1 to width do 
      (let ((y height))
        (let ((ch (aref grid x y))
              (ch2 (if (and (not (= (+ x 1) width)) (onboard-p grid (+ x 1) y)) 
                       (aref grid (+ x 1) y) 
                       #\#)))
          (when (and (char= ch #\#)
                     (char= ch2 #\.))
            (format t "placed L at ~a ~a ~%" (+ x 1) y)
            (setf (aref grid (+ x 1) y) #\L)))))))


(defun botline-obstacle-left (grid) 
  (let ((width (grid-width grid))
	(height (grid-height grid)))
    ;; horizontal scans topline
    (loop for x from 1 to width do 
      (let ((y height))
        (let ((ch (aref grid x y))
              (ch2 (if (and (not (= x 1)) (onboard-p grid (- x 1) y)) 
                       (aref grid (- x 1) y) 
                       #\#)))
          (when (and (char= ch #\#)
                     (char= ch2 #\.))
            (format t "placed J at ~a ~a ~%" (- x 1) y)
            (setf (aref grid (- x 1) y) #\J)))))))

;; =======================
;; Left side obstacle above / below

(defun leftline-obstacle-above (grid) 
  (let ((width (grid-width grid))
	(height (grid-height grid)))     
    (loop for y from 1 to height do 
      (let* ((x 1)
             (x2 1)
             (y2 (- y 1)))        
        (let ((ch (aref grid x y))
              (ch2 (if (and (not (= y2 1)) (onboard-p grid x y2))
                       (aref grid x2 y2) 
                       #\#)))
          (when (and (char= ch #\#)
                     (char= ch2 #\.))
            (format t "placed L at ~a ~a ~%" x2 y2)
            (setf (aref grid x2 y2) #\L)))))))


(defun leftline-obstacle-below (grid) 
  (let ((width (grid-width grid))
	(height (grid-height grid)))     
    (loop for y from 1 to height do 
      (let* ((x 1)
             (x2 1)
             (y2 (+ y 1)))        
        (let ((ch (aref grid x y))
              (ch2 (if (and (not (= y2 height)) (onboard-p grid x y2))
                       (aref grid x2 y2) 
                       #\#)))
          (when (and (char= ch #\#)
                     (char= ch2 #\.))
            (format t "placed F at ~a ~a ~%" x2 y2)
            (setf (aref grid x2 y2) #\F)))))))


;; ============================================= 
;; rightline-obstacle-above
;; rightline-obstacle-below 
(defun rightline-obstacle-above (grid) 
  (let ((width (grid-width grid))
	(height (grid-height grid)))     
    (loop for y from 1 to height do 
      (let* ((x  width)
             (x2 x)
             (y2 (- y 1)))        
        (let ((ch (aref grid x y))
              (ch2 (if (and (not (= y2 1)) (onboard-p grid x y2))
                       (aref grid x2 y2) 
                       #\#)))
          (when (and (char= ch #\#)
                     (char= ch2 #\.))
            (format t "placed J at ~a ~a ~%" x2 y2)
            (setf (aref grid x2 y2) #\J)))))))


(defun rightline-obstacle-below (grid) 
  (let ((width (grid-width grid))
	(height (grid-height grid)))     
    (loop for y from 1 to height do 
      (let* ((x  width)
             (x2 x)
             (y2 (+ y 1)))        
        (let ((ch (aref grid x y))
              (ch2 (if (and (not (= y2 height)) (onboard-p grid x y2))
                       (aref grid x2 y2) 
                       #\#)))
          (when (and (char= ch #\#)
                     (char= ch2 #\.))
            (format t "placed 7 at ~a ~a ~%" x2 y2)
            (setf (aref grid x2 y2) #\7)))))))


;; ===============================================

(defun leftline-f-o-f (grid) 
  (let ((width (grid-width grid))
	(height (grid-height grid)))     
    (loop for y from 1 to height do 
      (let* ((x 1)
             (x2 1)
             (x3 1)
             (y2 (+ y 1))
             (y3 (+ y 2)))        
        (when (and (onboard-p grid x y)
                   (onboard-p grid x2 y2)
                   (onboard-p grid x3 y3))
        (let ((ch  (aref grid x y))
              (ch2 (aref grid x2 y2))
              (ch3 (aref grid x3 y3)))
          (when (and (char= ch #\F)
                     (char= ch2 #\.)
                     (char= ch3 #\F))
            (format t "left line FOF : placed L at ~a ~a ~%" x2 y2)
            (setf (aref grid x2 y2) #\L))))))))


(defun leftline-l-o-l (grid) 
  (let ((width (grid-width grid))
	(height (grid-height grid)))     
    (loop for y from 1 to height do 
      (let* ((x 1)
             (x2 1)
             (x3 1)
             (y2 (+ y 1))
             (y3 (+ y 2)))        
        (when (and (onboard-p grid x y)
                   (onboard-p grid x2 y2)
                   (onboard-p grid x3 y3))
        (let ((ch  (aref grid x y))
              (ch2 (aref grid x2 y2))
              (ch3 (aref grid x3 y3)))
          (when (and (char= ch #\L)
                     (char= ch2 #\.)
                     (char= ch3 #\L))
            (format t "left line LOL : placed F at ~a ~a ~%" x2 y2)
            (setf (aref grid x2 y2) #\F))))))))

;; ==================================================================

(defun rightline-7-o-7 (grid) 
  (let ((width (grid-width grid))
	(height (grid-height grid)))     
    (loop for y from 1 to height do 
      (let* ((x  width)
             (x2 x)
             (x3 x)
             (y2 (+ y 1))
             (y3 (+ y 2)))        
        (when (and (onboard-p grid x y)
                   (onboard-p grid x2 y2)
                   (onboard-p grid x3 y3))
        (let ((ch  (aref grid x y))
              (ch2 (aref grid x2 y2))
              (ch3 (aref grid x3 y3)))
          (when (and (char= ch #\7)
                     (char= ch2 #\.)
                     (char= ch3 #\7))
            (format t "right line 7o7 : placed J at ~a ~a ~%" x2 y2)
            (setf (aref grid x2 y2) #\J))))))))


(defun rightline-j-o-j (grid) 
  (let ((width (grid-width grid))
	(height (grid-height grid)))     
    (loop for y from 1 to height do 
      (let* ((x  width)
             (x2 x)
             (x3 x)
             (y2 (+ y 1))
             (y3 (+ y 2)))        
        (when (and (onboard-p grid x y)
                   (onboard-p grid x2 y2)
                   (onboard-p grid x3 y3))
        (let ((ch  (aref grid x y))
              (ch2 (aref grid x2 y2))
              (ch3 (aref grid x3 y3)))
          (when (and (char= ch #\J)
                     (char= ch2 #\.)
                     (char= ch3 #\J))
            (format t "right line JoJ : placed 7 at ~a ~a ~%" x2 y2)
            (setf (aref grid x2 y2) #\7))))))))


;; ==============================================

(defun topline-f-o-f (grid) 
  (let ((width (grid-width grid))
	(height (grid-height grid)))     
    (loop for x from 1 to width do 
      (let* ((x2 (+ x 1))
             (x3 (+ x 2))
             (y 1)
             (y2 y)
             (y3 y))        
        (when (and (onboard-p grid x y)
                   (onboard-p grid x2 y2)
                   (onboard-p grid x3 y3))
        (let ((ch  (aref grid x y))
              (ch2 (aref grid x2 y2))
              (ch3 (aref grid x3 y3)))
          (when (and (char= ch #\F)
                     (char= ch2 #\.)
                     (char= ch3 #\F))
            (format t "topline f-o-f : placed 7 at ~a ~a ~%" x2 y2)
            (setf (aref grid x2 y2) #\7))))))))


(defun topline-7-o-7 (grid) 
  (let ((width (grid-width grid))
	(height (grid-height grid)))     
    (loop for x from 1 to width do 
      (let* ((x2 (+ x 1))
             (x3 (+ x 2))
             (y 1)
             (y2 y)
             (y3 y))        
        (when (and (onboard-p grid x y)
                   (onboard-p grid x2 y2)
                   (onboard-p grid x3 y3))
        (let ((ch  (aref grid x y))
              (ch2 (aref grid x2 y2))
              (ch3 (aref grid x3 y3)))
          (when (and (char= ch #\7)
                     (char= ch2 #\.)
                     (char= ch3 #\7))
            (format t "topline 7-o-7 : placed F at ~a ~a ~%" x2 y2)
            (setf (aref grid x2 y2) #\F))))))))

;; ===============================================

(defun botline-l-o-l (grid) 
  (let ((width (grid-width grid))
	(height (grid-height grid)))     
    (loop for x from 1 to width do 
      (let* ((x2 (+ x 1))
             (x3 (+ x 2))
             (y 1)
             (y2 y)
             (y3 y))        
        (when (and (onboard-p grid x y)
                   (onboard-p grid x2 y2)
                   (onboard-p grid x3 y3))
        (let ((ch  (aref grid x y))
              (ch2 (aref grid x2 y2))
              (ch3 (aref grid x3 y3)))
          (when (and (char= ch #\L)
                     (char= ch2 #\.)
                     (char= ch3 #\L))
            (format t "topline l-o-l : placed 7 at ~a ~a ~%" x2 y2)
            (setf (aref grid x2 y2) #\7))))))))


(defun botline-j-o-j (grid) 
  (let ((width (grid-width grid))
	(height (grid-height grid)))     
    (loop for x from 1 to width do 
      (let* ((x2 (+ x 1))
             (x3 (+ x 2))
             (y 1)
             (y2 y)
             (y3 y))        
        (when (and (onboard-p grid x y)
                   (onboard-p grid x2 y2)
                   (onboard-p grid x3 y3))
        (let ((ch  (aref grid x y))
              (ch2 (aref grid x2 y2))
              (ch3 (aref grid x3 y3)))
          (when (and (char= ch #\J)
                     (char= ch2 #\.)
                     (char= ch3 #\J))
            (format t "topline j-o-j : placed L at ~a ~a ~%" x2 y2)
            (setf (aref grid x2 y2) #\L))))))))

;; ===============================================

(defun vertical-f-o-l (grid) 
  (let ((width (grid-width grid))
	(height (grid-height grid)))     
    (loop for x from 1 to width do 
      (loop for y from 1 to height do 
      (let* ((x2 x)
             (x3 x)             
             (y2 (+ y 1))
             (y3 (+ y 2)))        
        (when (and (onboard-p grid x y)
                   (onboard-p grid x2 y2)
                   (onboard-p grid x3 y3))
        (let ((ch  (aref grid x y))
              (ch2 (aref grid x2 y2))
              (ch3 (aref grid x3 y3)))
          (when (and (char= ch #\F)
                     (char= ch2 #\.)
                     (char= ch3 #\L))
            (format t "vertical f-o-l : placed | at ~a ~a ~%" x2 y2)
            (setf (aref grid x2 y2) #\|)))))))))


(defun vertical-7-o-j (grid) 
  (let ((width (grid-width grid))
	(height (grid-height grid)))     
    (loop for x from 1 to width do 
      (loop for y from 1 to height do 
      (let* ((x2 x)
             (x3 x)             
             (y2 (+ y 1))
             (y3 (+ y 2)))        
        (when (and (onboard-p grid x y)
                   (onboard-p grid x2 y2)
                   (onboard-p grid x3 y3))
        (let ((ch  (aref grid x y))
              (ch2 (aref grid x2 y2))
              (ch3 (aref grid x3 y3)))
          (when (and (char= ch #\7)
                     (char= ch2 #\.)
                     (char= ch3 #\J))
            (format t "vertical 7-o-j : placed | at ~a ~a ~%" x2 y2)
            (setf (aref grid x2 y2) #\|)))))))))

;; ===========================================
;; horizontal middley rules 


(defun horizontal-f-o-7 (grid) 
  (let ((width (grid-width grid))
	(height (grid-height grid)))     
    (loop for x from 1 to width do 
      (loop for y from 1 to height do 
      (let* ((x2 (+ x 1))
             (x3 (+ x 2))
             (y2 y)
             (y3 y))
        (when (and (onboard-p grid x y)
                   (onboard-p grid x2 y2)
                   (onboard-p grid x3 y3))
        (let ((ch  (aref grid x y))
              (ch2 (aref grid x2 y2))
              (ch3 (aref grid x3 y3)))
          (when (and (char= ch #\F)
                     (char= ch2 #\.)
                     (char= ch3 #\7))
            (format t "horizontal f-o-7 : placed -- at ~a ~a ~%" x2 y2)
            (setf (aref grid x2 y2) #\-)))))))))



(defun horizontal-l-o-j (grid) 
  (let ((width (grid-width grid))
	(height (grid-height grid)))     
    (loop for x from 1 to width do 
      (loop for y from 1 to height do 
      (let* ((x2 (+ x 1))
             (x3 (+ x 2))
             (y2 y)
             (y3 y))
        (when (and (onboard-p grid x y)
                   (onboard-p grid x2 y2)
                   (onboard-p grid x3 y3))
        (let ((ch  (aref grid x y))
              (ch2 (aref grid x2 y2))
              (ch3 (aref grid x3 y3)))
          (when (and (char= ch #\L)
                     (char= ch2 #\.)
                     (char= ch3 #\J))
            (format t "horizontal l-o-j : placed -- at ~a ~a ~%" x2 y2)
            (setf (aref grid x2 y2) #\-)))))))))
    
;; ==============================================

(defun boxed-out-north-west (grid) 
  (let ((width (grid-width grid))
	(height (grid-height grid)))     
    (loop for x from 1 to width do 
      (loop for y from 1 to height do 
      (let* ((x2 (+ x 1))  (y2 y)             
             (x3 x)        (y3 (+ 1 y)))
        (when (and (onboard-p grid x y)
                   (onboard-p grid x2 y2)
                   (onboard-p grid x3 y3))
        (let ((ch  (aref grid x y))
              (ch2 (aref grid x2 y2))
              (ch3 (aref grid x3 y3)))
          (when (and (char= ch #\.)
                     (or (char= ch2 #\F)(char= ch2 #\L))
                     (or (char= ch3 #\7) (char= ch3 #\F)))
            (format t "boxed-out-nw : placed J at ~a ~a ~%" x y)
            (setf (aref grid x y) #\J)))))))))



(defun boxed-out-south-west (grid) 
  (let ((width (grid-width grid))
	(height (grid-height grid)))     
    (loop for x from 1 to width do 
      (loop for y from 1 to height do 
      (let* ((x2 x)  (y2 (- y 1))             
             (x3 (+ x 1))   (y3 y))
        (when (and (onboard-p grid x y)
                   (onboard-p grid x2 y2)
                   (onboard-p grid x3 y3))
        (let ((ch  (aref grid x y))
              (ch2 (aref grid x2 y2))
              (ch3 (aref grid x3 y3)))
          (when (and (char= ch #\.)
                     (or (char= ch2 #\L)(char= ch2 #\J))
                     (or (char= ch3 #\L) (char= ch3 #\F)))
            (format t "boxed-out-sw : placed 7 at ~a ~a ~%" x y)
            (setf (aref grid x y) #\7)))))))))



(defun boxed-out-north-east (grid) 
  (let ((width (grid-width grid))
	(height (grid-height grid)))     
    (loop for x from 1 to width do 
      (loop for y from 1 to height do 
      (let* ((x2 (- x 1))  (y2 y)
             (x3 x)   (y3 (+ y 1)))
        (when (and (onboard-p grid x y)
                   (onboard-p grid x2 y2)
                   (onboard-p grid x3 y3))
        (let ((ch  (aref grid x y))
              (ch2 (aref grid x2 y2))
              (ch3 (aref grid x3 y3)))
          (when (and (char= ch #\.)
                     (or (char= ch2 #\7)(char= ch2 #\J))
                     (or (char= ch3 #\7) (char= ch3 #\F)))
            (format t "boxed-out-ne : placed L at ~a ~a ~%" x y)
            (setf (aref grid x y) #\L)))))))))


(defun boxed-out-south-east (grid) 
  (let ((width (grid-width grid))
	(height (grid-height grid)))     
    (loop for x from 1 to width do 
      (loop for y from 1 to height do 
      (let* ((x2 x)  (y2 (- y 1))             
             (x3 (- x 1))   (y3 y))
        (when (and (onboard-p grid x y)
                   (onboard-p grid x2 y2)
                   (onboard-p grid x3 y3))
        (let ((ch  (aref grid x y))
              (ch2 (aref grid x2 y2))
              (ch3 (aref grid x3 y3)))
          (when (and (char= ch #\.)
                     (or (char= ch2 #\L)(char= ch2 #\J))
                     (or (char= ch3 #\7) (char= ch3 #\J)))
            (format t "boxed-out-se : placed F at ~a ~a ~%" x y)
            (setf (aref grid x y) #\F)))))))))

;; ===================================================================
;; fully determined a square can only connect to two other squares 

(defun det-ne (grid) 
  (let ((width (grid-width grid))
	(height (grid-height grid)))     
    (loop for x from 1 to width do 
      (loop for y from 1 to height do 
      (let* ((x2 (- x 1))  (y2 y)
             (x3 x)   (y3 (+ y 1)))
        (when (and (onboard-p grid x y)
                   (onboard-p grid x2 y2)
                   (onboard-p grid x3 y3))
        (let ((ch  (aref grid x y))
              (ch2 (aref grid x2 y2))
              (ch3 (aref grid x3 y3)))
          (when (and (char= ch #\.)
                     (or (char= ch2 #\L)(char= ch2 #\F)(char= ch2 #\-))
                     (or (char= ch3 #\J) (char= ch3 #\|)(char= ch3 #\L)))
            (format t "det-ne : placed 7 at ~a ~a ~%" x y)
            (setf (aref grid x y) #\7)))))))))


(defun det-nw (grid) 
  (let ((width (grid-width grid))
	(height (grid-height grid)))     
    (loop for x from 1 to width do 
      (loop for y from 1 to height do 
      (let* ((x2 (+ x 1))  (y2 y)
             (x3 x)   (y3 (+ y 1)))
        (when (and (onboard-p grid x y)
                   (onboard-p grid x2 y2)
                   (onboard-p grid x3 y3))
        (let ((ch  (aref grid x y))
              (ch2 (aref grid x2 y2))
              (ch3 (aref grid x3 y3)))
          (when (and (char= ch #\.)
                     (or (char= ch2 #\J)(char= ch2 #\-)(char= ch2 #\7))
                     (or (char= ch3 #\J) (char= ch3 #\|)(char= ch3 #\L)))
            (format t "det-nw : placed F at ~a ~a ~%" x y)
            (setf (aref grid x y) #\F)))))))))


(defun det-se (grid) 
  (let ((width (grid-width grid))
	(height (grid-height grid)))     
    (loop for x from 1 to width do 
      (loop for y from 1 to height do 
      (let* ((x2 x)  (y2 (- y 1))
             (x3 (- x 1))  (y3 y))
        (when (and (onboard-p grid x y)
                   (onboard-p grid x2 y2)
                   (onboard-p grid x3 y3))
        (let ((ch  (aref grid x y))
              (ch2 (aref grid x2 y2))
              (ch3 (aref grid x3 y3)))
          (when (and (char= ch #\.)
                     (or (char= ch2 #\7)(char= ch2 #\|)(char= ch2 #\F))
                     (or (char= ch3 #\L) (char= ch3 #\-)(char= ch3 #\F)))
            (format t "det-se : placed J at ~a ~a ~%" x y)
            (setf (aref grid x y) #\J)))))))))



(defun det-sw (grid) 
  (let ((width (grid-width grid))
	(height (grid-height grid)))     
    (loop for x from 1 to width do 
      (loop for y from 1 to height do 
      (let* ((x2 x)  (y2 (- y 1))
             (x3 (- x 1))  (y3 y))
        (when (and (onboard-p grid x y)
                   (onboard-p grid x2 y2)
                   (onboard-p grid x3 y3))
        (let ((ch  (aref grid x y))
              (ch2 (aref grid x2 y2))
              (ch3 (aref grid x3 y3)))
          (when (and (char= ch #\.)
                     (or (char= ch2 #\7)(char= ch2 #\|)(char= ch2 #\F))
                     (or (char= ch3 #\J) (char= ch3 #\-)(char= ch3 #\7)))
            (format t "det-sw : placed L at ~a ~a ~%" x y)
            (setf (aref grid x y) #\L)))))))))


;; ======================================================================
;; consistency checks 

(defun consistency-j-left (grid)
  (let ((width (grid-width grid))
	(height (grid-height grid)))       
    (loop for x from 1 to width do 
    (loop for y from 1 to height do 
      (let* ((x2 x)  
             (y2 (- y 1))
             (x3 (- x 1))  
             (y3 y))
        (when (and (onboard-p grid x y)
                   (onboard-p grid x2 y2)
                   (onboard-p grid x3 y3))
        (let ((ch  (aref grid x y))
              (ch2 (aref grid x2 y2))
              (ch3 (aref grid x3 y3)))
          (when (and (char= ch #\J)
                     (or (char= ch2 #\7)(char= ch2 #\-)(char= ch2 #\L))
                     (or (char= ch3 #\J) (char= ch3 #\|)(char= ch3 #\7)))
            (throw 'inconsistent (list x y))))))))))

  


; what gets passed in as a macro ?
;; how do  i write a macro again ? 
(defmacro foo (a b c)
  `(dolist (v ,a)
     (format t "hello world ~%")))

(defmacro match (chars-string-conditions @body)
  `(let ((i 0))
     (dolist (chars-string ,chars-string-conditions)
       (format t "~a : got ~a ~%" i chars-string)
       (incf i))))
  

;; is ch - equal char wise to any of the other listed args ?
(defun char-any-p (ch &rest args)
  (catch 'found
    (dolist (a args)
      (when (char= ch a)  
        (throw 'found t)))
    nil))
  

;; ============================================================================
;;
;;        ch1
;;    ch2 ch  ch3
;;        ch4 
;; based on all these things we can determine if there is an inconsistency , or determined answer
;; or still as yet undetermined
;;
;;

(defparameter *rule-fired* nil)

;; if not on board - given an obstacle by default - which equivalent for our purposes
;; choices at any point # 7 F J L - | 
;;
;;      n 
;;   w  ch  e
;;      s 


;; =========================================================================
;;  Logical consequence rules 
;;  If connects to two of four possible , two do not talk , the other two must 
;;  therefore determines what should be at x y 
;; - i have six rules for these - 
;;
;;        J-L# 
;;  J|7#  <ch>  ?
;;         ? 
;;   
(defun rule1 (grid ch x y n w e s)
  (when (and 
         (char-any-p ch #\.)
         (char-any-p n #\J #\- #\L #\#)
         (char-any-p w #\J #\| #\7 #\#))
    (setf (aref grid x y) #\F)
    ;;(format t "fired rule 1 placed #\F at ~a ~a ~%" x y)
    (setq *rule-fired* t)    
    t
    ))


;;       J-L# 
;;       <ch>  |#LF  
;;         ? 
;; if top and left do not talk to <ch> then <ch> must be F corner 
(defun rule2 (grid ch x y n w e s)
  (when (and 
         (char-any-p ch #\.)
         (char-any-p n #\J #\- #\L #\#)
         (char-any-p e #\L #\| #\F #\#))
    (setf (aref grid x y) #\7)
    ;;(format t "fired rule 2 placed #\7 at ~a ~a ~%" x y)
    (setq *rule-fired* t)    
    t
    ))


;; choices  | - # 7 J L F 
;;         ?
;;  |#7J  <ch>  |#LF  
;;         ? 
;; if neither side talks , must be pass through
(defun rule3 (grid ch x y n w e s)
  (when (and 
         (char-any-p ch #\.)
         (char-any-p w #\| #\# #\7 #\J)
         (char-any-p e #\L #\| #\F #\#))
    (setf (aref grid x y) #\|)
    ;;(format t "fired rule 3 placed #\| at ~a ~a ~%" x y)
    (setq *rule-fired* t)    
    t
    ))


;;         ?
;;  |#7J  <ch>  
;;        -#7F 
;; if top and left do not talk to <ch> then <ch> must be F corner 
(defun rule4 (grid ch x y n w e s)
  (when (and 
         (char-any-p ch #\.)
         (char-any-p w #\| #\# #\7 #\J)
         (char-any-p s #\- #\# #\7 #\F))
    (setf (aref grid x y) #\L)
    ;;(format t "fired rule 4 placed #\L at ~a ~a ~%" x y)
    (setq *rule-fired* t)    
    t
    ))


;; choices  | - # 7 J L F 
;;        #JL- 
;;     ?  <ch> ?
;;        #7F- 
;;
(defun rule5 (grid ch x y n w e s)
  (when (and 
         (char-any-p ch #\.)
         (char-any-p n #\# #\J #\L #\-)
         (char-any-p s #\# #\7 #\F #\-))
    (setf (aref grid x y) #\-)
    ;;(format t "fired rule 5 placed #\- at ~a ~a ~%" x y)
    (setq *rule-fired* t)    
    t
    ))


;;         ?
;;     ?  <ch> #|LF
;;        -#7F
;;
(defun rule6 (grid ch x y n w e s)
  (when (and 
         (char-any-p ch #\.)
         (char-any-p e #\| #\# #\L #\F)
         (char-any-p s #\- #\# #\7 #\F))
    (setf (aref grid x y) #\J)
    ;;(format t "fired rule 6 placed #\J at ~a ~a ~%" x y)
    (setq *rule-fired* t)    
    t
    ))

;; ===============================================================
;; direct connection logical steps 
;; usually shorter number of components since less options to connect into a square
;; than to ignore a square
;;
;; example : 
;;  - . -   then logically . has to be a - 
;;
;;
;;        |7F 
;;   -FL  <ch>   ?
;;         ?   
;;
;;
(defun rule7 (grid ch x y n w e s)
  (when (and 
         (char-any-p ch #\.)
         (char-any-p n #\| #\7 #\F)
         (char-any-p w #\- #\F #\L))
    (setf (aref grid x y) #\J)
    ;;(format t "fired rule 7 placed #\J at ~a ~a ~%" x y)
    (setq *rule-fired* t)    
    t
    ))


;;
;;        |7F 
;;   ?    <ch>  -J7
;;         ?
;;
;;
(defun rule8 (grid ch x y n w e s)
  (when (and 
         (char-any-p ch #\.)
         (char-any-p n #\| #\7 #\F)
         (char-any-p e #\- #\J #\7))
    (setf (aref grid x y) #\L)
    ;;(format t "fired rule 8 placed #\L at ~a ~a ~%" x y)
    (setq *rule-fired* t)    
    t
    ))


;;
;;          ?
;;    -LF  <ch>  ?
;;         |LJ
;;
(defun rule9 (grid ch x y n w e s)
  (when (and 
         (char-any-p ch #\.)
         (char-any-p w #\- #\L #\F)
         (char-any-p s #\| #\L #\J))
    (setf (aref grid x y) #\7)
    ;;(format t "fired rule 9 placed #\7 at ~a ~a ~%" x y)
    (setq *rule-fired* t)    
    t
    ))



;;
;;          ?
;;     ?   <ch>  -J7 
;;         |LJ
;;
(defun rule10 (grid ch x y n w e s)
  (when (and 
         (char-any-p ch #\.)
         (char-any-p e #\- #\J #\7)
         (char-any-p s #\| #\L #\J))
    (setf (aref grid x y) #\F)
    ;;(format t "fired rule 10 placed #\F at ~a ~a ~%" x y)
    (setq *rule-fired* t)    
    t
    ))



;;
;;          ?
;;    -LF  <ch>  -J7 
;;          ?
;;
(defun rule11 (grid ch x y n w e s)
  (when (and 
         (char-any-p ch #\.)
         (char-any-p w #\- #\L #\F)
         (char-any-p e #\- #\J #\7))
    (setf (aref grid x y) #\-)
    ;;(format t "fired rule 11 placed #\- at ~a ~a ~%" x y)
    (setq *rule-fired* t)    
    t
    ))


;;
;;          |7F
;;    ?    <ch>  ?
;;          |JL
;;
(defun rule12 (grid ch x y n w e s)
  (when (and 
         (char-any-p ch #\.)
         (char-any-p n #\| #\7 #\F)
         (char-any-p s #\| #\J #\L))
    (setf (aref grid x y) #\|)
    ;;(format t "fired rule 12 placed #\| at ~a ~a ~%" x y)
    (setq *rule-fired* t)    
    t
    ))





    
;;       ch1
;;   ch2 ch ch3 
;;       ch4 
;;
(defun heuristic (grid)
  (let ((width (grid-width grid))
	(height (grid-height grid)))       
    (format t "initial heuristic board")
    (show-textgrid grid)
    ;; 
    (loop for x from 1 to width do 
    (loop for y from 1 to height do 
      (let* ( (p1x x)(p1y (- y 1)) ; above
              (p2x (- x 1))(p2y y) ; left
              (p3x (+ x 1))(p3y y) ; right 
              (p4x x)(p4y (+ y 1)) ; down
              (ch1 #\#)
              (ch2 #\#)
              (ch3 #\#)
              (ch4 #\#)
              (ch (aref grid x y)) ; centre
              )
        (when (onboard-p grid p1x p1y) (setq ch1 (aref grid p1x p1y)))
        (when (onboard-p grid p2x p2y) (setq ch2 (aref grid p2x p2y)))
        (when (onboard-p grid p3x p3y) (setq ch3 (aref grid p3x p3y)))
        (when (onboard-p grid p4x p4y) (setq ch4 (aref grid p4x p4y)))
        ;; 
        (when (rule1 grid ch x y ch1 ch2 ch3 ch4) 
        ;;  (show-textgrid grid)
          )
        ;; 
        (when (rule2 grid ch x y ch1 ch2 ch3 ch4) 
        ;;  (show-textgrid grid)
          )
        ;;
        (when (rule3 grid ch x y ch1 ch2 ch3 ch4) 
        ;;  (show-textgrid grid)
          )
        ;;
        (when (rule4 grid ch x y ch1 ch2 ch3 ch4) 
        ;;  (show-textgrid grid)
          )
        ;;
        (when (rule5 grid ch x y ch1 ch2 ch3 ch4) 
        ;;  (show-textgrid grid)
          )
        ;;
        (when (rule6 grid ch x y ch1 ch2 ch3 ch4) 
        ;;  (show-textgrid grid)
          )
        ;; 
        (when (rule7 grid ch x y ch1 ch2 ch3 ch4) 
        ;;  (show-textgrid grid)
          )
        ;; 
        (when (rule8 grid ch x y ch1 ch2 ch3 ch4) 
        ;;  (show-textgrid grid)
          )
        ;;
        (when (rule9 grid ch x y ch1 ch2 ch3 ch4) 
        ;;  (show-textgrid grid)
          )
        ;;
        (when (rule10 grid ch x y ch1 ch2 ch3 ch4) 
        ;;  (show-textgrid grid)
          )
        ;;
        (when (rule11 grid ch x y ch1 ch2 ch3 ch4) 
        ;;  (show-textgrid grid)
          )
        ;;
        (when (rule12 grid ch x y ch1 ch2 ch3 ch4) 
        ;;  (show-textgrid grid)
          )
        ;;
        )))))
          

                    
(defun position-factor (x y)
  (+ 1 (* (- x 1) 1000) (- y 1)))

(position-factor 1 1)
(position-factor 3 26)


;; | takes 2 microseconds to print.
;; - takes 3 microseconds to print.
;; F takes 5 microseconds to print.
;; 7 takes 7 microseconds to print.
;; L takes 11 microseconds to print.
;; J takes 13 microseconds to print.

(defun print-factor (ch x y)
  (let ((pf (position-factor x y)))
    (cond 
      ((char= ch #\.) 0)
      ((char= ch #\#) 0)
      ((char= ch #\|) (* 2 pf))
      ((char= ch #\-) (* 3 pf))
      ((char= ch #\F) (* 5 pf))
      ((char= ch #\7) (* 7 pf))
      ((char= ch #\L) (* 11 pf))
      ((char= ch #\J) (* 13 pf))
      (t (error "bad char")))))
      
(defun score (grid)
  (let ((width (grid-width grid))
	(height (grid-height grid))
        (total 0))
    (loop for x from 1 to width do 
      (loop for y from 1 to height do 
        (let ((ch (aref grid x y)))
          (when (not (or (char= ch #\#) (char= ch #\.)))
            (incf total (print-factor ch x y))))))
    total))

                   
(defun run (grid)
  (let ((width (grid-width grid))
	(height (grid-height grid)))           
    (let ((*rule-fired* t))
      (loop while *rule-fired* do 
        (setq *rule-fired* nil)
        (heuristic grid))
      (show-textgrid grid)
      (score grid))))


(defun part1 () 
  (run *in*))

;; > (part1) 
;; 8023509727  ..... answer accepted ! ayay!

;; ======== part 2 =================

;;  lazy and resort to smt z3 solver see if it can shed some light on problem 
;; 
;; try *ex* first to see if can be solved 

(defun z3-trans (ch)
  (cond 
    ((char= ch #\#) "W") ; wall
    ((char= ch #\-) "H") ; horz
    ((char= ch #\|) "V") ; vert 
    ((char= ch #\J) "J") ; j 
    ((char= ch #\L) "L") ; L
    ((char= ch #\F) "F") ; F
    ((char= ch #\7) "7") ; 7
    (t (error "z3-trans bad char"))))

(defun z3-un-trans (ch)
  (cond 
    ((char= ch #\W) #\#) ; wall
    ((char= ch #\H) #\-) ; horz
    ((char= ch #\V) #\|) ; vert 
    ((char= ch #\J) #\J) ; j 
    ((char= ch #\L) #\L) ; L
    ((char= ch #\F) #\F) ; F
    ((char= ch #\7) #\7) ; 7
    (t (error "z3-un-trans bad char"))))



#|

do want to bloat the number of boolean variables
or just make the variables we have take
appropriate rules 
** non bloat 

|#    

;; choices remind me what the choices are 
;; traces are choices anything not a wall
(defparameter *choices* (list #\# #\L #\F #\J #\7 #\- #\| ))    
(defparameter *traces* (list      #\L #\F #\J #\7 #\- #\| ))    

(defun z3-defs (grid)
  (let ((width (grid-width grid))
	(height (grid-height grid))
        )        
    (format t "; boolean definitions for all squares on board ~%")
    (loop for y from 1 to height do 
      (loop for x from 1 to width do 
        (format t "~%; line 1212 square ~a ~a ~%" x y)
        ;; for whatever any possible grid can contain - these variables are defined
        (dolist (c1 *choices*)               
          (format t "(declare-const s_~a_~a_~a Bool)~%" x y (z3-trans c1)))
        
        (let ((ch (aref grid x y)))
          (cond 
            ((char= ch #\.) 
             ;; undetermined square cannot know any more yet
             nil)
            (t
             (format t "~%; known square ~a ~a~%" x y)
             (format t "(assert s_~a_~a_~a)~%" x y (z3-trans ch))
             )))))))


                

    
(defun z3-all-unique (grid)
  (let ((width (grid-width grid))
	(height (grid-height grid))
        )        
    (format t "; rule - every unknown square must be a trace of some sort~%")
    (format t "; remember - z3-trans translate illegal characters to letters~%")
    (loop for y from 1 to height do 
      (loop for x from 1 to width do 
        (let ((ch (aref grid x y)))
          (when (char= ch #\.)
            (format t "; undetermined square ~a ~a~%" x y)
            ;; every missing . square must be a trace
            (format t "(assert (or ")
            (dolist (c1 *traces*)
              (format t "s_~a_~a_~a " x y (z3-trans c1)))
            (format t "))~%")
            ;; not a wall 
            (format t "; not a wall~%")
            (format t "(assert (not s_~a_~a_~a))~% " x y (z3-trans #\#))
            (format t "; if it is one choice - cannot be another choice~%")            
            ;; only one trace can be true 
            (dolist (c1 *traces*)
              (dolist (c2 *choices*)
                (when (not (char= c1 c2))
                  (format t "(assert (=> s_~a_~a_~a (not s_~a_~a_~a)))~%" 
                          x y (z3-trans c1)
                          x y (z3-trans c2)))))                         
            ))))
            ;; 
    ))

    
        
    ;;     (dolist (c1 *choices*)
    ;;       (dolist (c2 *choices*)
    ;;         (when (not (char= c1 c2))            
    ;;           (format t "(assert (=> s_~a_~a_~a (not s_~a_~a_~a)))~%" 
    ;;                   x y c1
    ;;                   x y c2
    ;;                      ))))))
    ;; 
    ;; t))
    ;; ;; (loop for x from 1 to width do 
    ;; ;;   (loop for y from 1 to height do 
        
(defun z3-footer ()
  (format t "(check-sat)~%")
  (format t "(get-model)~%"))


(defun z3 ()
  (let ((grid *in*))
    ;; solve it 
    (run grid)
    ;; 
    (with-open-file (stream "test-in.smt2" :direction :output :if-exists :supersede)
      (let ((*standard-output* stream))
        (z3-defs grid)
        (z3-all-unique grid)
        ;; 
        ;;
        ;; 
        (z3-footer)
        ))))

;; (ql:quickload :split-sequence)
;;

;; (DEFINE-FUN S_87_59_V NIL BOOL FALSE)
;;     first    second   third four  fifth
(defun decode ()
  (let* ((grid *in*)
         (width (grid-width grid))
         (height (grid-height grid))
         (grid2 (make-array (list (+ width 1)(+ height 1)) :initial-element #\.)))
    (with-open-file (stream "test-out.smt2" :direction :input)
      (read stream)
      (let ((sexprs (read stream)))
        (dolist (sexp sexprs)
          (let* ((result (fifth sexp)))
            (when (eq result 'true)
              (let* (
                 (square (second sexp))
                 (square-string (format nil "~a" square))
                 (square-items (split-sequence:split-sequence #\_ square-string))
                 (x (parse-integer (second square-items)))
                 (y (parse-integer (third square-items)))
                 (ch (z3-un-trans (char (format nil "~a" (fourth square-items)) 0)))
                     )            
                (assert (characterp ch))
                (assert (integerp x))
                (assert (integerp y))
                (setf (aref grid2 x y) ch)
                (format t "~a : ~a ~a ~a~%" sexp x y ch)
                ))))))
    grid2))


(defparameter *in-sol* 
  (progn
    (z3)
    (decode)))
  
  


;; after run the grid 
;; (defun explore (grid)
  
 
  
