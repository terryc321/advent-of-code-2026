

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

(defun to-grid2(x) x)

(defparameter *in* (read-input "../input.txt"))
(defparameter *in1* (to-grid (subseq *in* 0 9)))
(defparameter *in2* (to-grid (subseq *in* 10 17)))
(defparameter *in3* (to-grid (subseq *in* 18 27)))
(defparameter *in4* (to-grid (subseq *in* 28 45)))
(defparameter *in5* (to-grid (subseq *in* 46 95)))

(defparameter *ex* (read-input "../example.txt"))
(defparameter *ex1* (to-grid (subseq *ex* 0 7)))
(defparameter *ex2* (to-grid (subseq *ex* 8 15)))
(defparameter *ex3* (to-grid (subseq *ex* 16 25)))

;; expect each {start & end} row to be all #\# chars 
;; convert to grid
(defun to-grid (lines)
  (let* ((rows (length lines))
         (cols (length (first lines)))
         (arr (make-array (list cols rows) :initial-element #\#)))
    (let ((y -1))
    (loop for line in lines do 
      (incf y)
      (let ((x -1))                
        (loop for ch across line do 
          (incf x)
          ;; (format t "setting ~a ~a => ~a ~%" x y ch)
          (setf (aref arr x y) ch))))
      arr)))

(defun show (g)
  (destructuring-bind (w h) (array-dimensions g)
    (loop for y from 0 to (- h 1) do 
      (format t "~%")
      (loop for x from 0 to (- w 1) do 
        (format t "~a" (aref g x y))))))

(defun copy (g)
  (destructuring-bind (w h) (array-dimensions g)
    (let ((out (make-array (list w h) :initial-element #\#)))
      (loop for y from 0 to (- h 1) do 
        (loop for x from 0 to (- w 1) do 
          (setf (aref out x y) (aref g x y))))
      out)))

(defun check-copy ()
  (let ((cp (copy *ex1*)))
    (setf (aref cp 0 0) #\!)
    (assert (equalp (aref *ex1* 0 0) #\#))))

;; robots and other robots are all in different playfields since crystals #\# are not passable
;; @ robots 
;; S shelters 
;; for a given grid find all the robots and shelters 
;; for each robot - breadth first search to find nearest shelter
(defun find-shelters (g)
  (destructuring-bind (w h) (array-dimensions g)
    (let ((shelters '()))
      (loop for y from 0 to (- h 1) do 
        (loop for x from 0 to (- w 1) do 
          (let ((ch (aref g x y)))
            (when (and (characterp ch)
                       (char= ch #\S))
              (setq shelters (cons (list x y) shelters))))))
      shelters)))

(defun find-robots (g)
  (destructuring-bind (w h) (array-dimensions g)
    (let ((robots '()))
      (loop for y from 0 to (- h 1) do 
        (loop for x from 0 to (- w 1) do 
          (let ((ch (aref g x y)))
            (when (and (characterp ch)
                       (char= ch #\@))
              (setq robots (cons (list x y) robots))))))
      robots)))

(defun onboard (g x y)
    (destructuring-bind (w h) (array-dimensions g)
      (and (>= x 0)(< x w)
           (>= y 0)(< y h))))

(defun emptyp (g x y)
  (and (onboard g x y)
       (equalp (aref g x y) #\.)))
  
;; ongrid == in array and not on the edge !
(defun ongrid (g x y)
    (destructuring-bind (w h) (array-dimensions g)
      (and (>= x 1)(< x (- w 1))
           (>= y 1)(< y (- h 1)))))

(defun my-merge (xs ys)
  (cond 
    ((or (null xs)(null ys)) nil)
    (t (cons (list (car xs) (car ys)) (my-merge (cdr xs)(cdr ys))))))

;; suppose *ex1* start point (1,1) target point is (5,5) 
(defun bfs(g)
  ;; sorted left to right
  (let* ((robots (find-robots g))
         (shelters (find-shelters g))
         (robot-shelters (my-merge robots shelters))
         (total 0))    
    (dolist (robot-shelter robot-shelters)
      (destructuring-bind ((rx ry)(sx sy)) robot-shelter        
        (let ((n (bfs-workman g rx ry sx sy)))
          (incf total n)
          (format t "robot at ~a ~a , shelter at ~a ~a => ~a~%" rx ry sx sy n)  
        )))
    total))
      

(defun bfs-workman(g px py tx ty)
  (catch 'solved        
    (destructuring-bind (w h) (array-dimensions g)
      ;; work grid copy cg exclusively
      (let ((cg (copy g))
            (n 0)
            (made-progress t))        
        ;; set start position of robot px,py to be zero 
        (setf (aref cg px py) 0)        
        (loop while made-progress do 
          (setq made-progress nil)
          (format t "iteration ~a ~%" n)
          ;; scan for any level n , find square , see if we can place a n+1 at n s e w 
          (loop for y from 0 to (- h 1) do 
            (loop for x from 0 to (- w 1) do 
              (let ((elem (aref cg x y)))
                
                (when (and (integerp elem) (= elem n)) ;; aha! found item
                  (let ((x2 x)(y2 (- y 1))) ;; north
                    (when (ongrid cg x2 y2) 
                      (let ((e (aref cg x2 y2)))
                        (when (and (characterp e) (or (char= e #\.)(char= e #\S)))
                          (setf (aref cg x2 y2) (+ n 1))
                          (setq made-progress t)))))

                  (let ((x2 x)(y2 (+ y 1))) ;; south
                    (when (ongrid cg x2 y2) 
                      (let ((e (aref cg x2 y2)))
                        (when (and (characterp e) (or (char= e #\.)(char= e #\S)))
                          (setf (aref cg x2 y2) (+ n 1))
                          (setq made-progress t)))))

                  (let ((x2 (+ 1 x))(y2 y)) ;; east
                    (when (ongrid cg x2 y2) 
                      (let ((e (aref cg x2 y2)))
                        (when (and (characterp e) (or (char= e #\.)(char= e #\S)))
                          (setf (aref cg x2 y2) (+ n 1))
                          (setq made-progress t)))))

                  (let ((x2 (- x 1))(y2 y)) ;; west
                    (when (ongrid cg x2 y2) 
                      (let ((e (aref cg x2 y2)))
                        (when (and (characterp e) (or (char= e #\.)(char= e #\S)))
                          (setf (aref cg x2 y2) (+ n 1))
                          (setq made-progress t)))))))))
          
          ;; increment level
          (incf n)
          ;; check if target reached
          (when (integerp (aref cg tx ty))
            (show cg)
            (throw 'solved (aref cg tx ty))))
        ))
    (error "not solved!")))
        

(defun example1 ()
  (let ((vals (mapcar #'bfs (list *ex1* *ex2* *ex3*))))
    (format t "vals => ~a : prod ~a ~%" vals (apply #'* vals))))
;; vals => (28 36 48) : prod 48384 

(defun part1 ()
  (let ((vals   (mapcar #'bfs (list *in1* *in2* *in3* *in4* *in5*))))
    (format t "vals => ~a : prod ~a ~%" vals (apply #'* vals))))
;; vals => (52 112 72 156 604) : prod 39510761472 .... answer accepted !
;; used copy of grid and simply inputted numbers into the array itself if either #\. or #\S 
;; check if shelter square had an integer at that location - if so - solved 
;; if no solution found - we throw error


;; day 10 part 2 
;; we need to move them all together ?
;; 




    
    
  
