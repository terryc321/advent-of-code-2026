

(defpackage :fun 
  (:use :cl))
(in-package :fun)

(ql:quickload :uiop)


(defun take (n list)
  "Return up to the first N elements of LIST."
  (if (or (<= n 0) (null list))
      '()
      (cons (car list) (take (1- n) (cdr list)))))

(defun drop (n list)
  "Return LIST with up to the first N elements removed."
  (cond ((<= n 0) list)
        ((null list) '())
        (t (drop (1- n) (cdr list)))))

;; Examples:
(take 3 '(10 20 30 40 50)) ; => (10 20 30)
(take 9 '(10 20))             ; => (10 20)
(drop 2 '(10 20 30 40 50)) ; => (30 40 50)
(drop 9 '(10 20))             ; => NIL


(defparameter *grid* (make-hash-table :test 'equalp))
(defparameter *grid2* (make-hash-table :test 'equalp))

(defparameter *hash* (make-hash-table :test 'eql))


(defun bi-connect (x y)
  (format t "connecting ~a <=> ~a ~%" x y)
  ;; forward x -> y 
  (let ((out (gethash x *hash*)))
    (cond
      ((and out (member y out)) nil)
      (out (setf (gethash x *hash*) (cons y out)))
      (t (setf (gethash x *hash*) (list y)))))
  ;; backward y -> x 
  (let ((out (gethash y *hash*)))
    (cond
      ((and out (member x out)) nil)
      (out (setf (gethash y *hash*) (cons x out)))
      (t (setf (gethash y *hash*) (list x))))))


;; split based on dash 
;; split 2nd based on comma separated CSV values
(defun process-line (line) 
  (destructuring-bind (before after) (uiop:split-string line :separator "-")
    (let ((after2 (uiop:split-string after :separator ",")))
      (let ((connections (mapcar #'parse-integer (cons before after2))))
        (format t "connections ~a~%" connections)
        ;; (assert (apply #'and 
        (let ((src (car connections))
              (dests (cdr connections)))
          (format t "src ~a : dests ~a ~%" src dests)
          (mapcar (lambda (d) (bi-connect src d)) dests)

        ;; (mapcar (lambda (xs)
        ;;           (let* ((src (car xs)) ;; links are two ways
        ;;                  (dests (cdr xs)))
        ;;             (mapcar (lambda (dest) (connect src dest )) dests)))
        ;;         connections)
          t
        )))))


;; uiop:read-file-string
(defun lines (name)
  (mapcar #'process-line (uiop:read-file-lines name))
  t)


(defun setup()
  (lines "../input.txt")
  (find-corners)
  (find-edges))

;; 
(setup)

(defparameter *corners*
  (let ((corners nil))
    (maphash (lambda (k v) 
               (when (= (length v) 2) 
                 (format t "corner? ~a : ~a ~%" k v)
                 (setq corners (cons k corners))
                 )
               ) *hash*)
    corners))

(defparameter *edges* 
  (let ((edges nil))
    (maphash (lambda (k v) 
               (when (= (length v) 3) (format t "edge? ~a : ~a ~%" k v)
                     (setq edges (cons k edges))
                     )
               ) *hash*)
    edges))

(defun edge-p (x) (if (member x *edges*) t nil))
(defun corner-p (x) (if (member x *corners*) t nil))
(defun connects-to (x) (gethash x *hash*))

(defun discover ()
  (let* ((original (first *corners*))
         (x original)
         (corner-count 1)
         (seen nil))
    (assert (corner-p x))
    (catch 'done 
    (loop while t do 
      (let* ((nexts (remove-if (lambda (x) (member x seen)) 
                               (remove-if-not (lambda (y) (or (edge-p y)(corner-p y))) 
                                              (connects-to x))))
             (next (if nexts (car nexts) 'no)))
        (when (eq next 'no) (throw 'done t))
        (when (corner-p next) (incf corner-count))
        (setq seen (cons x seen)) 
        ;; ??
        (when (= next original) (throw 'done t))
        (setq x next)        
        (format t "next ~a : seen ~a~%" x seen))))))
        

(defun edge-or-corner-p (y) (or (edge-p y)(corner-p y)))

;; find perimeter given a corner and edge
(defun perim (c e)
  (let* ((seen nil)
         (current e))
    (assert (corner-p c))
    (assert (edge-p e))
    (assert (member e (connects-to c)))
    (setq seen (list c))    
    (catch 'done 
    (loop while t do 
      (let* ((an-edge-or-corner (remove-if-not #'edge-or-corner-p (connects-to current)))
             (new-edge-or-corner (remove-if (lambda (x) (member x seen)) an-edge-or-corner)))
        ;; remember current
        (setq seen (cons current seen))
        ;; expect only 1 new edge or corner
        (assert (= (length new-edge-or-corner) 1))
        ;; label next
        (let ((next (car new-edge-or-corner)))
          (when (corner-p next)
            (setq seen (cons next seen))
            (throw 'done t))
          (setq current next)))))
    seen))

(defun outer ()
  (let* ((side1 (perim 369 404))
         (side2 (perim 103 1679))
         (side3 (perim 957 1545))
         (side4 (perim 1341 1495))
         (sides (append side1 side2 side3 side4)))
    (let ((result nil)
          (tail sides))
      (catch 'done
        (loop while tail do
          (cond             
            ((member (car tail) (cdr tail))) 
            (t (setq result (cons (car tail) result))))
          (setq tail (cdr tail))))
      result)))

;;    (mapcar (lambda (x) (remove-if (member x (append side1 side2 side3 side4)))

;; once identified the perimeter - any point connected to the perimeter not on the perimeter
;; itself forms a newer internal perimiter
;; ultimately there will be only one point left in the internal perimeter 
;; given square 41 sided , odd number so there is a central square.
;; viz 3 x 3 square 


#|
corners (369 1341 103 957)
edges 

FUN> (length *edges*)
156 (8 bits, #x9C, #o234, #b10011100)

+ 4 corners = 160 perimeter , is it square ?


;; sly -- ellided results 

;; find corners (2 points)
;; find edges (3 points)
;; find middle - somewhere 
;; arbitrary coordinates
|#


;; 41 x 41 square , total perimeter count - no duplicates is 160 -- confirmed.
;; (+ 41 40 40 39)
;; one full size + two sides missing one corner each + one side missing 2 corners
;; 160 (8 bits, #xA0, #o240, #b10100000)

;; we need to cumulatively collect seen from previous inner calls or we could pull something
;; connected but is outside the perimeter as we slowly close the net inwards
(defun inner (seen)
  (let ((new nil))
    (loop for s in seen do 
      (let ((xs (remove-if (lambda (y) (member y seen)) (connects-to s))))
        (loop for x in xs do 
          (cond 
            ((member x new) nil)
            (t (setq new (cons x new)))))))
    (values new (append new seen))))



(defun repr ()
  (let ((seen (outer))
        (new nil))
    (catch 'done 
    (loop while t do 
           (multiple-value-bind (fresh seen2) (inner seen)
             (format t "~a ~%length ~a~%~%" fresh (length fresh))
             (when (null fresh) (throw 'done t))
             (setq seen seen2))))))


(defun part1() (repr))

;; (part1) ... 
;; ...
;; (509 386 1600 835 1553 1640 1026 779 840 195 673 1539 39 832 1653 131 645 357
;;  1435 224 794 432 1633 991) 
;; length 24
;; 
;; (721 276 1307 1066 429 256 333 662 559 1262 742 680 828 1003 358 1403) 
;; length 16
;; 
;; (1664 1541 809 1455 756 236 1167 766) 
;; length 8
;; 
;; (1676)  .. answer accepted !
;; length 1

;; ================== PART TWO ===============================

(defun top-row () 
  (let ((ids (perim 369 404))
        (x 1)
        (y 1))
    (loop for id in ids do 
      (format t "~a => ~a,~a ~%" id x y)
      (setf (gethash (list x y) *grid*) id)
      (setf (gethash id *grid*) (list x y))
      (incf x))))

(defparameter *x* 2) ;; 2nd column ?huh
(defparameter *y* 2) ;; 2nd row

;; 
(top-row)
;; hack!!
;; (setf (gethash 1679 *grid*) (list 1 2))
;; (setf (gethash (list 1 2) *grid*) 1679)

;; what point connects id id2 which is not already in hash table *grid*
(defun both-connects(id1 id2)
  (let ((set1 (connects-to id1))
        (set2 (connects-to id2))
        (res nil))    
    (loop for s in set1 do 
      (when (and (member s set2) (not (gethash s *grid*))) (setq res (cons s res))))
    res))

(defun find-odd-man(id)
  (let ((xs (remove-if (lambda (x) (gethash x *grid*)) (connects-to id))))
    (car xs)))
        
    
(defun next-row ()
  (loop for y from 2 to 41 do 
    (loop for x from 1 to 41 do 
      (cond
        ((= x 1)  ;; start of next row 
         (let ((id (find-odd-man (gethash (list x (- y 1)) *grid*))))
           (setf (gethash (list x y) *grid*) id)
           (setf (gethash id *grid*) (list x y))
           (format t "odd man : set ~a ~a <> ~a ~%" x y id)
         ))
        (t 
         (let* ((left (gethash (list (- x 1) y) *grid*))
                (up (gethash (list x (- y 1)) *grid*))
                (nexts (both-connects left up)))
           (assert (= (length nexts) 1))
           (let ((id (car nexts)))
             (setf (gethash id *grid*) (list x y))
             (setf (gethash (list x y) *grid*) id)
             (format t "left ~a : up ~a : set ~a ~a <> ~a ~%" left up x y id))))))))
      
;;
(next-row)

(defun flip-x (xy)
  (destructuring-bind (x y) xy 
    (list (- 42 x) y)))

(defun flip-y (xy)
  (destructuring-bind (x y) xy 
    (list x (- 42 y))))


;; rotate it also ?
(defun rot90dev ()
  (let ((size 3))
    (loop for y from 1 to size do 
    (loop for x from 1 to size do 
      (format t "translate ~a,~a => ~a,~a ~%" x y (- (+ size 1) y) x)))))

(defun rot90 (xy)
  (destructuring-bind (x y) xy 
    (let ((size 41))
    (list (- (+ size 1) y) x))))

(defun displacement (xy)
  (destructuring-bind (x y) xy 
    (list (+ x 19) (+ y 25))))

;; what transformation takes 
(defun transforms ()
  ;; correspond ids 1 2 3 at current position
  (let ((pts `((5 14)(34 32)(10 5))))
    (mapcar (lambda (pt) (displacement (rot90 pt))) pts)))

(defparameter *spins* nil)


;; The light with ID 1 goes at coordinates 47,30.
;; The light with ID 2 goes at coordinates 29,59.
;; The light with ID 3 goes at coordinates 56,35.

(defun guess (pts depth path)
  (when (not (member pts *spins* :test #'equalp))
    (setq *spins* (cons pts *spins*))    
    (format t "added ~a : ~a to spins~%" path pts)

    (destructuring-bind ((x y)(x2 y2)(x3 y3)) pts 
      (let ((dx (- x 47)) (dy (- y 30))
            (dx2 (- x2 29)) (dy2 (- y2 59))
            (dx3 (- x3 56)) (dy3 (- y3 35)))
        (format t "delta id1 of ~a ~a ~%" dx dy)
        (format t "delta id2 => ~a ~a ~%" dx2 dy2)
        (format t "delta id3 => ~a ~a ~%" dx3 dy3))))
  ;; 
  (cond 
    ((and (equalp (first pts) '(47 30))
          (equalp (second pts) '(29 59))
          (equalp (third pts) '(56 35)))
     (format t "solved ~a ~%" path))
    (t    
     (let ((max-depth 12))
       (cond 
         ((> depth max-depth) nil)
         (t (guess (mapcar #'rot90 pts) (+ depth 1) (cons 'rot90 path))
            (guess (mapcar #'flip-x pts) (+ depth 1) (cons 'flip-x path))
            (guess (mapcar #'flip-y pts) (+ depth 1) (cons 'flip-y path))))))))

(defun start-guess ()
  (let ((pts `((5 14)(34 32)(10 5))))
    (guess pts 0 nil)))
         
         
    

;; given X find P such that P does not already have a coordinate 
;; and that P connects to two points that already have a coordinate
;; (defun find-next-row-item (start) 
;;   (let ((xs (connects-to start)))
;;     (remove-if-not (lambda (x) 
;;                      (cond
;;                        ;; rmemove it - already gridded
;;                        ((gethash x *grid*) nil)
;;                        ((
;;                          
;;                          
;;                          )
;;                      xs))))

;; ================ make some pretty pictures ================
(defun dump-svg ()
  (with-open-file (stream "test.svg" :direction :output :if-exists :supersede)
    (format stream "<svg width=\"8000\" height=\"8000\"
     xmlns=\"http://www.w3.org/2000/svg\">~%")

    (format stream "<rect width=\"100%\" height=\"100%\" fill=\"black\" />~%")
    
    (loop for y from 1 to 41 do 
      (loop for x from 1 to 41 do 
        ;; size was 200
        (let* ((size 100)(px (* size x))(py (* size y))(radius (floor size 2))
               (id (gethash (list x y) *grid*)))
          ;;(format t "~a ~%" px)
          ;; 
          (format stream "<circle cx=\"~a\" cy=\"~a\" r=\"~a\" fill=\"~a\" />~%"
                  px py radius
                  (cond 
                    ((and (= x 47)(= y 30)) "red") ;; these coordinates outside the 41 x 41 grid ?
                    ((and (= x 29)(= y 59)) "red")
                    ((and (= x 56)(= y 35)) "red")
                    ((or (= id 1) (= id 2) (= id 3)) "pink")
                    ((edge-p id) "yellow")
                    ((corner-p id) "red")
                    ((> id 999) "blue")
                    (t "green")))

          (format stream "<text x=\"~a\" y=\"~a\" font-size=\"~a\" text-anchor=\"middle\" fill=\"~a\">~a</text>~%"   px ;;(- px (floor size 8))
               (+ py (floor size 8))
                  radius 
                  (if (> id 1000) "black" "black")
                  (if (> id 999) (- id 1000) id)
                  )          
          )))

    (format stream "<text x=\"150\" y=\"125\" font-size=\"60\" text-anchor=\"middle\" fill=\"white\">SVG</text>~%")

    (format stream "</svg>~%")
   ))


(defun part2 ()
  (let ((id 2026))
    (destructuring-bind (x y)  (displacement (rot90 (gethash id *grid*)))
      (format nil "~a,~a" x y))))

;; 
;; FUN> (part2)
;; "38,52" ...... answer accepted !



(defun dump-rotated-svg ()  
  (let ((temp (make-hash-table :test #'equalp)))
    (maphash (lambda (k v) 
               (cond
                 ((integerp k) (let ((v2 (rot90 v)))
                                 (setf (gethash k temp) v2)))
                 ((listp k) (let ((k2 (rot90 k)))
                              (setf (gethash k2 temp) v)))
                 (t (error "bad key val"))))
             *grid*)
    (let ((*grid* temp))
      (dump-svg))))


