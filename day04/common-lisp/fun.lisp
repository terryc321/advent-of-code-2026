
(defpackage :fun 
  (:use :cl))
(in-package :fun)

(ql:quickload :uiop)

(defparameter *maximum-string-length* 8)

;; uiop:read-file-string
(defun lines (name)
  (uiop:read-file-lines name))

;; 6 choices 
;; red orange yellow green blue violet
;; r o y g b v  
;; ? can be anything 

;; words provided maximum of 8 letters , so cutting it short not a problem
;; generator 
;; given a generator sequence preferably shortest possible 
;; r -> r r r r r r r 
;; find strings that match this 
;; 
;; longest will be maximum length of any matched string 

;; (defun generate (xs)
;;   (loop for ch across "roygbv" do
;;     (format t "checking ~a~%" ch)))
;; (concatenate 'string "asdf" "asdf")

(defun level-recur (n)
  (let ((base (list "r" "o" "y" "g" "b" "v")))
    (cond
      ((<= n 1) base)
      (t (let ((result nil))
           (loop for s in (level-recur (- n 1)) do 
             (loop for s2 in base do 
               (setq result (cons (concatenate 'string s s2) result))))
           result)))))


(defun level-one () 
  (list "r" "o" "y" "g" "b" "v"))

;; level-two   = level-recur 2
;; level-three = level-recur 3
;; level-four  = level-recur 4
;; level-five  = level-recur 5
;; level-six   = level-recur 6
;; level-seven = level-recur 7
;; level-eight = level-recur 8


;; (defun level-two ()
;;   (let ((result nil))
;;     (loop for s in (level-one) do 
;;       (loop for s2 in (level-one) do 
;;         (setq result (cons (concatenate 'string s s2) result))))
;;     result))
;; 
;; (defun level-three ()
;;   (let ((result nil))
;;     (loop for s in (level-two) do 
;;       (loop for s2 in (level-one) do 
;;         (setq result (cons (concatenate 'string s s2) result))))
;;     result))
;; 
;; (defun level-four ()
;;   (let ((result nil))
;;     (loop for s in (level-three) do 
;;       (loop for s2 in (level-one) do 
;;         (setq result (cons (concatenate 'string s s2) result))))
;;     result))
;; 
;; (defun level-five ()
;;   (let ((result nil))
;;     (loop for s in (level-four) do 
;;       (loop for s2 in (level-one) do 
;;         (setq result (cons (concatenate 'string s s2) result))))
;;     result))
;; 
;; (defun level-six ()
;;   (let ((result nil))
;;     (loop for s in (level-five) do 
;;       (loop for s2 in (level-one) do 
;;         (setq result (cons (concatenate 'string s s2) result))))
;;     result))
;; 
;; (defun level-seven ()
;;   (let ((result nil))
;;     (loop for s in (level-six) do 
;;       (loop for s2 in (level-one) do 
;;         (setq result (cons (concatenate 'string s s2) result))))
;;     result))
;; 
;; (defun level-eight ()
;;   (let ((result nil))
;;     (loop for s in (level-seven) do 
;;       (loop for s2 in (level-one) do 
;;         (setq result (cons (concatenate 'string s s2) result))))
;;     result))


;; just adds a copy of itself onto end of  itself "abc" => "abcabc" maybe duplicate better word
(defun replicate (s)
  (let ((result s))
    (loop while (< (length result) *maximum-string-length*) do
      (setq result (concatenate 'string result result)))
    result))

;; match a replicated word {s:"vvvv"} against given query word {q:"??v?"}
(defun matches (s2 q)
  (let ((s (replicate s2)))
    (catch 'mis-match
      (loop for i from 0 to (- (length q) 1) do
        ;; (format t "checking index ~a : ~a vs ~a ~%" i (char s i) (char q i))
        (cond
          ((char= #\? (char q i)) t)
          ((char= (char s i) (char q i)) t)
          (t (throw 'mis-match nil))))
      t)))

;; generate the pattern - start with level one - iterate over them 
;;   replicate each {S}... now atleast *maximum-string-length* long 
;;      for query in input  {Q}
;;         try to match the replicate {S} with query {Q}
;;               (matches S Q) 
;;              if it does - we can remove that query Q with a score of level we are currently at
;; -------- repeat increasing level each time ---

(defmacro level-macro (level)
 ;; level 1
    `(let ((patterns (mapcar #'replicate (level-recur ,level)))
           (level-removed 0)
           (to-remove nil))
      (loop for pat in patterns do
            ;; maphash => NIL
            (maphash (lambda (key value) 
                       (when (matches pat key)
                         (incf cost ,level)
                         (format t "key ~a can be generated from ~a with level of ~a ~%" key pat ,level)
                         (setq to-remove (cons key to-remove))))
                       hash)
            ;; ensure-removed 
            (loop for key in to-remove do               
              (remhash key hash))
            ;; 
            (setq to-remove nil))))
    



;; with level one
(defun part (filename)
  (let* ((input (lines filename))
         (hash (make-hash-table :test #'equalp))
         (cost 0)
         (hash-entries-count 0))
    ;; populate hash table with each query ??v?? entry in the input 
    (loop for i in input do 
      (incf hash-entries-count)
      (setf (gethash i hash) 0))

    (loop for i from 1 to 8 do 
      (level-macro i))

      (format t "hash ~a ~%" hash)
      (format t "total cost is ~a ~%" cost)
      cost))

;; ---- this was buggy --- we tried to do too much --- hash table and remove elements ...??
;; (defun part-one ()
;;   (part "../input.txt"))
;; 
;; (defun demo ()
;;   (part "../example.txt"))



(defun obtain-cost (query)
  (catch 'found
    (loop for level from 1 to *maximum-string-length* do 
      (let ((patterns (mapcar #'replicate (level-recur level))))
        (loop for pat in patterns do
          (when (matches pat query)
            (throw 'found level)))))
    (error "no solution!")))
    

(defun example ()
  (mapcar (lambda (s) (list s (obtain-cost s))) (list 
                                                 "rgbrgbrgbr"
                                                 "?rv"
                                                 "o??v???y"
                                                 "??bg?v??"
                                                 "??b?????"
                                                 "???"
                                                 )))

(defun part-one ()
  (let ((lines (lines "../input.txt")))
    (let* ((result (mapcar (lambda (s) (list s (obtain-cost s))) lines))
           (total (apply #'+ (mapcar #'second result))))
      (format t "we got a total of ~a ~%" total))))

;; answer accepted ! 7995
;; FUN> (part-one)
;; we got a total of 7995 
;; NIL

;; BUGGY old part one 
;; (part-one)
;; total cost is 5691 
;; 5691

            
