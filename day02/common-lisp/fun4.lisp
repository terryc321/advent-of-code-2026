
#|
rewrite ... ?

fun4.lisp - 
i think part1a is fast enough 

lets look at part2 



|#

(defpackage :fun 
  (:use :cl))
(in-package :fun)

(ql:quickload :uiop)

(defun words (name)
  (let ((file (uiop:read-file-string name)))
    (remove #\newline file)))


;;(defparameter *input* (words "../input.txt"))
(defvar *input* (words "../input.txt"))

#|

;; using defvar 
Evaluation took:
  0.000 seconds of real time
  0.000019 seconds of total run time (0.000018 user, 0.000001 system)
  100.00% CPU
  65,796 processor cycles
  0 bytes consed

obbvb -> 16
A robot with program roygbv would travel a total distance of 11.
A robot with program vbgyor would travel a total distance of 30.
A robot with program vvvvvv would travel a total distance of 35.

 cycle 
 r -> o -> y -> g -> b -> v 
 red orange yellow green blue violet -> back to red again

table 

left column where we are 

    <- dest -->
    r o y g b v
r   6 1 2 3 4 5
o   5 6 1 2 3 4 
y   4 5 6 1 2 3
g   3 4 5 6 1 2
b   2 3 4 5 6 1 
v   1 2 3 4 5 6 

|#


(declaim (optimize (speed 3)))

;;(declaim (inline convert-char distance))

(defun check() (mapcar #'brute '("obbvb" "roygbv" "vbgyor" "vvvvvv")))

(declaim (type (simple-array (simple-array t (*)) (*)) *table*))
(defparameter *table* 
  #(#(6 1 2 3 4 5)
    #(5 6 1 2 3 4)
    #(4 5 6 1 2 3 )
    #(3 4 5 6 1 2)
    #(2 3 4 5 6 1 )
    #(1 2 3 4 5 6)))


(declaim (inline convert-char))
;; declaring inline dropped the execution time down to 18 with 56 k cycles
;; FUN> (time (part1a))
;; Evaluation took:
;;   0.000 seconds of real time
;;   0.000018 seconds of total run time (0.000017 user, 0.000001 system)
;;   100.00% CPU
;;   56,212 processor cycles
;;   0 bytes consed


(defun convert-char (ch)
  (declare (type character ch))
  (cond
    ((char= ch #\r) 0)
    ((char= ch #\o) 1)
    ((char= ch #\y) 2)
    ((char= ch #\g) 3)
    ((char= ch #\b) 4)
    ((char= ch #\v) 5)
    (t (error "bad"))))
    
;; ;; converting character current/destination twice ??
;; (defun distance (current destination)
;;   (let ((c (the (integer 0 5) (convert-char current)))
;;         (d (the (integer 0 5) (convert-char destination))))
;;     (aref (aref *table* c) d)))
                 

(defun brute (str)
  (declare (type simple-string str))
  (let ((current 0)
        (total 0))
    (declare (type (integer 0 6) current)
             (type fixnum total))
    (loop for ch across str do
      (let* ((destination (convert-char ch))
             (cost (aref (aref *table* current) destination)))
          ;; (format t "ch => ~a : cost ~a ~%" ch cost)
        (setq current destination)
        (incf total cost)))
    total))

;; (brute "obbvb")  ;; 
;; (brute "roygbv") ;; 11
;; (brute "vbgyor") ;; 30
;; (brute "vvvvvv") ;; 35
(defun part1a ()
  (brute *input*))


;; Evaluation took:
;;   0.000 seconds of real time
;;   0.000025 seconds of total run time (0.000023 user, 0.000002 system)
;;   100.00% CPU
;;   84,464 processor cycles
;;   0 bytes consed

;;
;; Evaluation took:
;;   0.000 seconds of real time
;;   0.000037 seconds of total run time (0.000034 user, 0.000003 system)
;;   100.00% CPU
;;   127,648 processor cycles
;;   0 bytes consed
;;
;; Evaluation took:
;;   0.000 seconds of real time
;;   0.000052 seconds of total run time (0.000048 user, 0.000004 system)
;;   100.00% CPU
;;   179,616 processor cycles
;;   0 bytes consed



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
           
;; (instructions "obbvb")  ;; 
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

#|

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;; PART TWO ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

if i am going to rearrange input anyway we can simply translate input into count number of 
r = 
o =
y = 
g = 
b = 
v = 
then work from that , suppose the always take letter that will cause it to travel the furthest ?


suppose input "rybryb" , re-arrange to make the robot travel the furthest 
"roygbv" repeated indefinitely 
dont count current position e.g start on "r" in "roygbv" , we have "r" we travel forward 6
"roygbv-roygbv"
 ^12345 6   

if we wanted to have the longest - we need a way to determine what the longest would be
- if we perhaps simply "compute" where the cursor would be 

|#

;; case ecase ?? how change test from eql ??
(defun count-input (str)
  (let ((r 0)(o 0)(y 0)(g 0)(b 0)(v 0))
    (loop for ch across str do 
      (case ch 
        ((#\r) (incf r))
        ((#\o) (incf o))
        ((#\y) (incf y))
        ((#\g) (incf g))
        ((#\b) (incf b))
        ((#\v) (incf v))
        (t (error "letter not found"))))
    ;;`((r ,r)(o ,o)(y ,y)(g ,g)(b ,b)(v ,v))
    (list r o y g b v)))


;; sly - hwat is a sticker?
(defparameter *input-counts* (count-input *input*))

;; try -- reduce alist count 
;; keep track of the count so far ... what if all zeros ? ie all letters exhausted
;; (defun most (current arr count)
;;   (cond 
;;     ((char= current #\r) (most-r current arr count))
;;     ((char= current #\o) (most-o current arr count))
;;     ((char= current #\y) (most-y current arr count))
;;     ((char= current #\g) (most-g current arr count))
;;     ((char= current #\b) (most-b current arr count))
;;     ((char= current #\v) (most-v current arr count))
;;     (t (error "most bad character"))))

;; (defun red-count (arr) (aref arr 0))
;; (defun orange-count (arr) (aref arr 1))
;; (defun yellow-count (arr) (aref arr 2))
;; (defun green-count (arr) (aref arr 3))
;; (defun blue-count (arr) (aref arr 4))
;; (defun violet-count (arr) (aref arr 5))
;; 
;; (defun incr-red-count (arr n) (incf (aref arr 0) n))
;; (defun incr-orange-count (arr n) (incf (aref arr 1) n))
;; (defun incr-yellow-count (arr n) (incf (aref arr 2) n))
;; (defun incr-green-count (arr n) (incf (aref arr 3) n))
;; (defun incr-blue-count (arr n) (incf (aref arr 4) n))
;; (defun incr-violet-count (arr n) (incf (aref arr 5) n))

;; V12345 6
;; roygbv-roygbv
;; (defun most-r (current arr count) 
;;   (cond 
;;     ((char= current #\r)  



;; R O Y G B V - R O Y G B V
;; R - R 6
;; R - V 5
;; R - B 4
;; R - G 3 
;; R - Y 2 
;; R - O 1 

;; ;; ok for { y o y g b v  }
;; (defun symbol-to-char (sym)
;;   (second (assoc sym `((r #\r)(v #\v)(b #\b)(g #\g)(y #\y)(o #\o)))))
;; 
;; 
;; (defmacro when-s-macro (s inc exit)
;;   `(when (> ,s 0) (decf ,s) (incf total ,inc) (setq current ,(symbol-to-char s)) (throw ,exit t)))
;;   
;; ;; want to make macro-r but get |macro-r| ?? dont know how intern works 
;; ;; (intern (string-downcase (format nil "macro-~a" 'r)) *package*)
;; (defmacro clause-macro (s1 s2 s3 s4 s5 s6) 
;;   (let ((exit (gensym "exit"))) 
;;     `(catch ,exit 
;;        (when-s-macro s1 6 ,exit)
;;        (when-s-macro s2 5 ,exit)
;;        (when-s-macro s3 4 ,exit)
;;        (when-s-macro s4 3 ,exit)
;;        (when-s-macro s5 2 ,exit)
;;        (when-s-macro s6 1 ,exit)
;;        (error "bad char"))))
;; 
;;        ;; (when (> ,s1 0) (decf ,s1) (incf total 6) (setq current ,(symbol-to-char s1)) (throw 'exit t))
;;        ;; (when (> ,s1 0) (decf ,s1) (incf total 6) (setq current ,(symbol-to-char s1)) (throw 'exit t))
;;        ;; (when (> ,s1 0) (decf ,s1) (incf total 6) (setq current ,(symbol-to-char s1)) (throw 'exit t))
;;        ;; (when (> ,s1 0) (decf ,s1) (incf total 6) (setq current ,(symbol-to-char s1)) (throw 'exit t))
;;        ;; (when (> ,s1 0) (decf ,s1) (incf total 6) (setq current ,(symbol-to-char s1)) (throw 'exit t))
;;        ;; (when (> ,s1 0) (decf ,s1) (incf total 6) (setq current ,(symbol-to-char s1)) (throw 'exit t))
;; 
;; (defmacro macro-r ()  (clause-macro r v b g y o))
;; 
;; 
;; (macro-r)


;; ;;      R O Y G B V <- R O Y G B V 
;; ;;        1 2 3 4 5    6
(defmacro macro-r ()
  `(cond 
     ((> r 0) (decf r) (incf total 6) (setq current #\r))
     ((> v 0) (decf v) (incf total 5) (setq current #\v))
     ((> b 0) (decf b) (incf total 4) (setq current #\b))
     ((> g 0) (decf g) (incf total 3) (setq current #\g))
     ((> y 0) (decf y) (incf total 2) (setq current #\y))
     ((> o 0) (decf o) (incf total 1) (setq current #\o))
     (t (error "bad r"))))
;; 
;; 
;; ;;      R O Y G B V <- R O Y G B V 
;; ;;        1 2 3 4 5    6
(defmacro macro-o ()
  `(cond 
     ((> o 0) (decf o) (incf total 6) (setq current #\o))
     ((> r 0) (decf r) (incf total 5) (setq current #\r))
     ((> v 0) (decf v) (incf total 4) (setq current #\v))
     ((> b 0) (decf b) (incf total 3) (setq current #\b))
     ((> g 0) (decf g) (incf total 2) (setq current #\g))
     ((> y 0) (decf y) (incf total 1) (setq current #\y))
     (t (error "bad o"))))
;; 
;; 
(defmacro macro-y ()
  `(cond 
     ((> y 0) (decf y) (incf total 6) (setq current #\y))
     ((> o 0) (decf o) (incf total 5) (setq current #\o))
     ((> r 0) (decf r) (incf total 4) (setq current #\r))
     ((> v 0) (decf v) (incf total 3) (setq current #\v))
     ((> b 0) (decf b) (incf total 2) (setq current #\b))
     ((> g 0) (decf g) (incf total 1) (setq current #\g))
     (t (error "bad y"))))
;; 
;; 
(defmacro macro-g ()
  `(cond 
     ((> g 0) (decf g) (incf total 6) (setq current #\g))
     ((> y 0) (decf y) (incf total 5) (setq current #\y))
     ((> o 0) (decf o) (incf total 4) (setq current #\o))
     ((> r 0) (decf r) (incf total 3) (setq current #\r))
     ((> v 0) (decf v) (incf total 2) (setq current #\v))
     ((> b 0) (decf b) (incf total 1) (setq current #\b))
     (t (error "bad g"))))
;; 
;; ;; r o y g b v - r o y g b v
(defmacro macro-b ()
  `(cond 
     ((> b 0) (decf b) (incf total 6) (setq current #\b))
     ((> g 0) (decf g) (incf total 5) (setq current #\g))
     ((> y 0) (decf y) (incf total 4) (setq current #\y))
     ((> o 0) (decf o) (incf total 3) (setq current #\o))
     ((> r 0) (decf r) (incf total 2) (setq current #\r))
     ((> v 0) (decf v) (incf total 1) (setq current #\v))
     (t (error "bad b"))))


(defmacro macro-v ()
  `(cond 
     ((> v 0) (decf v) (incf total 6) (setq current #\v))
     ((> b 0) (decf b) (incf total 5) (setq current #\b))
     ((> g 0) (decf g) (incf total 4) (setq current #\g))
     ((> y 0) (decf y) (incf total 3) (setq current #\y))
     ((> o 0) (decf o) (incf total 2) (setq current #\o))
     ((> r 0) (decf r) (incf total 1) (setq current #\r))
     (t (error "bad v"))))



;; input is translated to 
(defun longest (r o y g b v)
  (let ((current #\r) ;; start at {r}oygbv-{r}oygbv-...
        (total 0))
    (catch 'done 
    (loop while (or (> r 0)(> o 0)(> y 0)(> g 0)(> b 0)(> v 0)) do 
      (format t "r~a o~a y~a g~a b~a v~a : total ~a  ~%" r o y g b v total)
      (cond 
        ((char= current #\r) (macro-r))
        ((char= current #\o) (macro-o))
        ((char= current #\y) (macro-y))
        ((char= current #\g) (macro-g))
        ((char= current #\b) (macro-b))
        ((char= current #\v) (macro-v))
        (t (error "unrecognised macro"))))
    total)))
    
(defun ex1 ()  (apply #'longest (count-input "rybryb")))
(defun ex2 ()  (apply #'longest (count-input "vrvbvg")))
(defun ex3 ()  (apply #'longest (count-input "groovyyoyo")))
(defun ex4 ()  (apply #'longest (count-input "roygbvroygbvroygbv")))

;; answer accepted !
(defun part2 () (apply #'longest (count-input *input*)))
;; 5509 (13 bits, #x1585)




;; =========== optimising part 2 ======================
;; optimise macro-r and r > 0 then current will then become r , which will call macro-r etc..
;; simply say ((> r 0) (decf r) (incf total 6) (setq current #\r))
;; ((> r 0) (incf total (* 6 r)) (setq r 0) (setq current #\r)) -- jump ahead



;; ;;      R O Y G B V <- R O Y G B V 
;; ;;        1 2 3 4 5    6
(defmacro macro-r2 ()
  `(cond 
     ((> r 0) (incf total (* 6 r)) (setq r 0) (setq current #\r))
     ((> v 0) (decf v) (incf total 5) (setq current #\v))
     ((> b 0) (decf b) (incf total 4) (setq current #\b))
     ((> g 0) (decf g) (incf total 3) (setq current #\g))
     ((> y 0) (decf y) (incf total 2) (setq current #\y))
     ((> o 0) (decf o) (incf total 1) (setq current #\o))
     (t (error "bad r"))))
;; 
;; 
;; ;;      R O Y G B V <- R O Y G B V 
;; ;;        1 2 3 4 5    6
(defmacro macro-o2 ()
  `(cond 
     ((> o 0) (incf total (* 6 o)) (setq o 0) (setq current #\o))
     ((> r 0) (decf r) (incf total 5) (setq current #\r))
     ((> v 0) (decf v) (incf total 4) (setq current #\v))
     ((> b 0) (decf b) (incf total 3) (setq current #\b))
     ((> g 0) (decf g) (incf total 2) (setq current #\g))
     ((> y 0) (decf y) (incf total 1) (setq current #\y))
     (t (error "bad o"))))
;; 
;; 
(defmacro macro-y2 ()
  `(cond 
     ((> y 0) (incf total (* 6 y)) (setq y 0) (setq current #\y))
     ((> o 0) (decf o) (incf total 5) (setq current #\o))
     ((> r 0) (decf r) (incf total 4) (setq current #\r))
     ((> v 0) (decf v) (incf total 3) (setq current #\v))
     ((> b 0) (decf b) (incf total 2) (setq current #\b))
     ((> g 0) (decf g) (incf total 1) (setq current #\g))
     (t (error "bad y"))))
;; 
;; 
(defmacro macro-g2 ()
  `(cond 
     ((> g 0) (incf total (* 6 g)) (setq g 0) (setq current #\g))
     ((> y 0) (decf y) (incf total 5) (setq current #\y))
     ((> o 0) (decf o) (incf total 4) (setq current #\o))
     ((> r 0) (decf r) (incf total 3) (setq current #\r))
     ((> v 0) (decf v) (incf total 2) (setq current #\v))
     ((> b 0) (decf b) (incf total 1) (setq current #\b))
     (t (error "bad g"))))
;; 
;; ;; r o y g b v - r o y g b v
(defmacro macro-b2 ()
  `(cond 
     ((> b 0) (incf total (* 6 b)) (setq b 0) (setq current #\b))
     ((> g 0) (decf g) (incf total 5) (setq current #\g))
     ((> y 0) (decf y) (incf total 4) (setq current #\y))
     ((> o 0) (decf o) (incf total 3) (setq current #\o))
     ((> r 0) (decf r) (incf total 2) (setq current #\r))
     ((> v 0) (decf v) (incf total 1) (setq current #\v))
     (t (error "bad b"))))


(defmacro macro-v2 ()
  `(cond 
     ((> v 0) (incf total (* 6 v)) (setq v 0) (setq current #\v))
     ((> b 0) (decf b) (incf total 5) (setq current #\b))
     ((> g 0) (decf g) (incf total 4) (setq current #\g))
     ((> y 0) (decf y) (incf total 3) (setq current #\y))
     ((> o 0) (decf o) (incf total 2) (setq current #\o))
     ((> r 0) (decf r) (incf total 1) (setq current #\r))
     (t (error "bad v"))))



;; input is translated to 
(defun longest2 (r o y g b v)
  (let ((current #\r) ;; start at {r}oygbv-{r}oygbv-...
        (total 0))
    (catch 'done 
    (loop while (or (> r 0)(> o 0)(> y 0)(> g 0)(> b 0)(> v 0)) do 
      ;;(format t "r~a o~a y~a g~a b~a v~a : total ~a  ~%" r o y g b v total)
      (cond 
        ((char= current #\r) (macro-r2))
        ((char= current #\o) (macro-o2))
        ((char= current #\y) (macro-y2))
        ((char= current #\g) (macro-g2))
        ((char= current #\b) (macro-b2))
        ((char= current #\v) (macro-v2))
        (t (error "unrecognised macro2"))))
    total)))
    
(defun ex1b ()  (apply #'longest2 (count-input "rybryb")))
(defun ex2b ()  (apply #'longest2 (count-input "vrvbvg")))
(defun ex3b ()  (apply #'longest2 (count-input "groovyyoyo")))
(defun ex4b ()  (apply #'longest2 (count-input "roygbvroygbvroygbv")))

;; answer accepted !
(defun part2b () (apply #'longest2 (count-input *input*)))
;; 5509 (13 bits, #x1585)

(defun check2a()
  (list (ex1) (ex2) (ex3) (ex4) (part2)))

(defun check2b()
  (list (ex1b) (ex2b) (ex3b) (ex4b) (part2b)))

#|
(time (check2a))
Evaluation took:
  0.003 seconds of real time
  0.002977 seconds of total run time (0.000470 user, 0.002507 system)
  100.00% CPU
  11,463,220 processor cycles
  0 bytes consed
  
(time (check2b))
Evaluation took:
  0.001 seconds of real time
  0.000351 seconds of total run time (0.000000 user, 0.000351 system)
  0.00% CPU
  1,754,912 processor cycles
  0 bytes consed

;; comment out format t line , just print answer at end 
FUN> (time (check2b))
Evaluation took:
  0.000 seconds of real time
  0.000077 seconds of total run time (0.000072 user, 0.000005 system)
  100.00% CPU
  276,158 processor cycles
  0 bytes consed
  
(32 33 55 103 5509)



|#




    
