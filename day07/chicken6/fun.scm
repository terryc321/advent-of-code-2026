

;; chicken-6 
;; (import chicken
(import (chicken process-context))
;; Get the current working directory (returns a string)
;;(current-directory)
;;(change-directory "day07/chicken6")

(import (chicken io)) ;; ??
(import (chicken format)) ;; format 
(import (srfi 1)) ;; first second 
(import (srfi 13))  ;; ??
(import (chicken string)) ;; string-split
(import (chicken pretty-print))
(import (matchable)) ;; match 
(import (chicken base)) ;; asserts
(import (scheme base))
;; Destructuring a nested list and a dotted tail
(match '((1 2) 3 4 5)
  (((a b) c . rest)
   (list a b c rest)))
;; => (1 2 3 (4 5))

;; Destructuring a vector
(match '#(10 20 30)
  (#(x y z) (+ x y z)))
;; => 60

(define (read-lines path)
  (with-input-from-file path
    (lambda ()
      (let loop ((lines '()))
        (let ((line (read-line)))
          (if (eof-object? line)
              (reverse lines)
              (loop (cons line lines))))))))

;; read file by lines and split 
(define (read-file file)
  (let ((input (read-lines file)))
    (map (lambda (line) (string-split line)) input)))

;; (define input (read-file "../input.txt"))



;; Split on whitespace (default delimiter is whitespace)
;; (string-split "10  20\t30   40")
;; => ("10" "20" "30" "40")

;; Split strictly on single spaces (preserves empty strings between consecutive spaces)
;; (string-split "a  b c" " " #t)
;; => ("a" "" "b" "c")

;; A is between B and C 
(define (betweens lines)
  (let* ((filtered (filter (lambda (line)
                             (and (= (length line) 6) 
                                  (string= (second line) "is")
                                  (string= (third line) "between")
                                  (string= (fifth line) "and")))
                           lines))
         (res (map (lambda (line) (list (string->symbol (first line))
                                        (string->symbol (fourth line))
                                        (string->symbol (sixth line))))
                   filtered)))
    res))

;;("MQ" "is" "+143,-26" "from" "RS")
;;  1     2     3        4       5
(define (distances lines)
  (let* ((filtered (filter (lambda (line)
                             (and (= (length line) 5) 
                                  (string= (second line) "is")
                                  (string= (fourth line) "from")))
                           lines))
         (res (map (lambda (line) (append (list (string->symbol (first line))
                                                (string->symbol (fifth line)))
                                          (parse-coord (third line))))
                   filtered)))
    res))

(define (parse-coord str)
  (let ((pair (string-split str ":,")))
    (map string->number pair)))

;; MR is at 13747,15166
;;  1 2   3   4
(define (positions lines)
  (let* ((filtered (filter (lambda (line)
                             (and (= (length line) 4) 
                                  (string= (second line) "is")
                                  (string= (third line) "at")))
                           lines))
         (res (map (lambda (line) (cons (string->symbol (first line))
                                          (parse-coord (fourth line))))
                   filtered)))
    res))


(define form1 positions)
(define form2 distances)
(define form3 betweens)

#|
(positions input2) gives each symbol a position (symbol - x - y )


|#

;; find definition symbol in knowns - case sensitive !
(define (find-known sym knowns)
  (cond
   ((null? knowns) #f)
   (#t (let ((hd (car knowns))
             (tl (cdr knowns)))
         (cond 
          ((eq? sym (first hd)) hd)
          (#t (find-known sym tl)))))))

;; positions = knowns
;; distances = A is distance X Y from B  (A B X Y)
;; betweens = A is between B and C (A B C)
;; classify them if length 3 they are betweens statements
;; classify them if length 4 they are relative distances statements
;; put them together 
;; use two stacks - if that rule is not required , discarded not put on next
;; stack 
;; when primary stack exhausted and flag if progress was made , 
;; if no progress made we stop
;; if progress made we simply swap stacks around and go again 
;; keep going until we locate the shovel 

(define (run file)
  (let* ((input (read-file file))
         (knowns (positions input))
         (s1 (append (distances input)
                     (betweens input)))
         (s2 '())
         (progress #f))
    (letrec ((foo (lambda (s1 s2 progress)
                    (cond 
                     ((and (null? s1) (not progress)) "done - no progress made" knowns)
                     ((and (null? s1) progress) "go again" (foo s2 '() #f))
                     (#t (let ((rule (car s1)))
                           (cond 
                            ((= (length rule) 3) ;; (A B C)  A is between B and C
                             (let ((a (first rule))(b (second rule))(c (third rule)))
                               ;; is a already known ? if so discard rule + pass progress
                               ;; if kb kc both known - we can enter position of a
                               (cond 
                                ((find-known a knowns) (foo (cdr s1) s2 progress))
                                (#t (let ((kb (find-known b knowns))
                                          (kc (find-known c knowns)))
                                      (cond 
                                       ((and kb kc) (let ((kbx (second kb))(kby (third kb))
                                                          (kcx (second kc))(kcy (third kc)))
                                                      (format #t "discovered ~a position ~%" a)
                                                      (set! knowns 
                                                        (cons (list a (/ (+ kbx kcx) 2)
                                                                    (/ (+ kby kcy) 2))
                                                              knowns))
                                                      ;; definitive progress + discard rule
                                                      (foo (cdr s1) s2 #t)))
                                       (#t 
                                        ;; no progress for this rule yet
                                        (foo (cdr s1) (cons (car s1) s2) progress))))))))
                            ((= (length rule) 4) ;; distance from (A B X Y)
                             (let ((a (first rule))(b (second rule))(x (third rule))(y (fourth rule)))
                               ;; if a is already known ? if so discard rule + pass progress
                               ;; if b is known - we can enter position of a 
                               (cond 
                                ((find-known a knowns) (foo (cdr s1) s2 progress))
                                (#t (let ((kb (find-known b knowns)))
                                      (cond
                                       (kb (let ((kbx (second kb))(kby (third kb)))
                                             (set! knowns (cons (list a (+ kbx x) (+ kby y)) knowns))
                                             (format #t "discovered ~a position ~%" a)
                                             ;; definitive progress + discard rule
                                             (foo (cdr s1) s2 #t)))
                                       (#t 
                                        ;; no progress for this rule yet
                                        (foo (cdr s1) (cons (car s1) s2) progress)
                                        )))))))
                            (#t (error "bad")))))))))
      (foo s1 s2 progress))))

(define (part1) (run "../input.txt"))
(define (example1) (run "../example.txt"))

;; (part1)
;; discovered QF position 
;; discovered DM position 
;; discovered RD position 
;; discovered SHOVEL position 
;; ((SHOVEL 10353 11370) (RD 10304 11398) (DM 10026 11375) (QF 10289 11293) (WNJHV 10043 11206) (DPVTW 10237 10933) (KP 9763 11457) (PTSBK 10453 11083) (CJWP 9673 11450) (KMQTS 10324 11290) (MFCNBS 10282 11235) (CF 10582 10876) (M 10521 10451) (BGP 9853 11464) (GPQMV 10110 11168) (K 1
;;  coordinates of the SHOVEL are 10353,11370

(define pts '())
;;(set! pts (part1))

#|

do we need to plot the points , how many are there ? 

|#

(import (scheme file) (chicken io)) ; CHICKEN 5/6

(define (dump-plot)
  (with-output-to-file "out.dat"
    (lambda ()
      (format #t "# this is plot data for part 2~%")
      (letrec ((foo (lambda (xs)
                      (cond 
                       ((null? xs) #f)
                     (#;TODO:  (let* ((triplet (car xs))
                                      (x (second triplet))
                                      (y (third triplet)))
                                 (format #t "~a ~a~%" x y)
                                 (foo (cdr xs))))))))
        (foo pts)
        (format #t "~%")))))


;; part2 - we extracted the locations of the points 

(define data
#(
(10353 11370)
(10304 11398)
(10026 11375)
(10289 11293)
(10043 11206)
(10237 10933)
(9763 11457)
(10453 11083)
(9673 11450)
(10324 11290)
(10282 11235)
(10582 10876)
(10521 10451)
(9853 11464)
(10110 11168)
(10199 11036)
(9723 11419)
(10643 11301)
(9517 11460)
(10166 11413)
(10107 11148)
(9540 11515)
(10131 11343)
(9470 11343)
(10617 10323)
(10076 11405)
(10432 11428)
(10641 11369)
(10014 11672)
(9939 11872)
(10617 10349)
(10021 10783)
(9716 11117)
(9533 11556)
(9442 11224)
(10425 10579)
(10817 11290)
(10138 11138)
(10223 11487)
(10109 10499)
(9825 10585)
(9635 11207)
(10367 10642)
(9976 11391)
(10351 11445)
(9217 11678)
(9933 11067)
(11111 16128)
(10611 10548)
(10973 11533)
(10021 11300)
(10249 11748)
(10712 11177)
(10089 11472)
(10485 11352)
(10099 11421)
(9655 11255)
(13095 15818)
(9829 11253)
(9914 11433)
(9990 11010)
(9739 11685)
(9810 11435)
(10507 11567)
(11050 11372)
(9906 11419)
(11236 16075)
(10860 11278)
(9629 11996)
(10263 11417)
(10418 10185)
(10009 10081)
(11151 16262)
(9774 11750)
(9484 12242)
(10079 11523)
(9902 11644)
(9808 11191)
(10081 11781)
(10834 14745)
(11089 16256)
(11177 16251)
(10742 16150)
(12168 16155)
(9176 11650)
(9849 11434)
(9249 11241)
(10623 10150)
(9749 11201)
(11159 11354)
(9868 11440)
(12053 15471)
(10265 11570)
(10298 10747)
(10980 15535)
(10570 11561)
(10004 11647)
(10947 15743)
(9955 11506)
(10941 11390)
(10261 11264)
(9979 10787)
(9768 11888)
(10971 16519)
(10914 15462)
(13007 15298)
(10538 11595)
(10815 15506)
(11153 16487)
(10502 11733)
(10434 11413)
(9848 11071)
(11090 11639)
(13656 15513)
(9757 11738)
(9392 11422)
(9918 10647)
(11294 16536)
(9859 12064)
(13193 15982)
(11056 16399)
(12851 14625)
(10645 11882)
(10421 14857)
(11495 15064)
(13139 15072)
(10036 11400)
(10637 15875)
(9662 12289)
(11167 16844)
(11167 16186)
(11042 15501)
(10133 11695)
(10587 14529)
(10490 11578)
(10311 10384)
(10819 16070)
(11020 16870)
(10089 11181)
(11258 16401)
(9711 10787)
(10986 16675)
(10886 16708)
(11198 16460)
(10524 11556)
(11093 15981)
(12762 15001)
(9646 11856)
(11214 15749)
(12896 16872)
(9621 10872)
(12027 15955)
(12093 15666)
(11785 15332)
(9721 11632)
(12156 15400)
(10463 11137)
(11449 16378)
(9929 11284)
(13158 15158)
(13107 14430)
(12986 15835)
(12931 15727)
(12638 15045)
(9583 11366)
(12181 16290)
(10827 10289)
(9908 11091)
(10782 15653)
(10476 11631)
(9306 12195)
(10635 15519)
(10393 14851)
(9983 10102)
(13204 15801)
(10408 15149)
(10943 15511)
(10037 11504)
(10051 10736)
(12814 15064)
(10923 16156)
(9802 11470)
(9571 11203)
(10661 15562)
(10963 15241)
(11115 16458)
(11444 15560)
(11026 16091)
(9481 11257)
(12449 15959)
(10364 10608)
(12369 15407)
(11357 16762)
(11159 16181)
(9885 11588)
(11622 15654)
(11847 15269)
(13697 14620)
(13378 15143)
(13338 16761)
(10284 11409)
(10696 15325)
(10409 11845)
(10919 11510)
(11287 16900)
(13691 15226)
(9241 11665)
(10219 11500)
(11610 15460)
(12097 15814)
(11248 15911)
(11432 11556)
(11041 16408)
(9936 11153)
(9680 11229)
(10630 10917)
(11390 16702)
(11281 15822)
(12660 15804)
(10661 15418)
(13417 15490)
(10088 11248)
(11068 11579)
(9935 12082)
(12537 15137)
(10035 10060)
(11213 16268)
(11108 15213)
(9799 11818)
(13747 15166)
))


;; (vector-length data) => 230 of them .
;; can we find a line that passes through most points ?
;; similarly can we find a line passing in the other direction through 
;; most points 
;;
;;
;;      x,y
;;               x2,y2
;;                          x3,y3
;;                                   x4,y4 
;;

;; AI helped co-linear equation 
(define (collinear x1 y1 x2 y2 x3 y3)
  (zero? (- (* (- x2 x1)(- y3 y1)) (* (- y2 y1)(- x3 x1)))))

;; up and to the right - north west 
;; iterate over all items in data (x,y) 
;; iterate over all items in data again find any different point (x2,y2)
;; iterate over all items in data again and find how many points collide 
;; with this line we have 
;; guaranteed different point if i =/= j on index into data 
(define (nw)
  (let ((lim (vector-length data))
        (best-score 0)
        (best '()))
    (letrec ((foo (lambda (i)
                    (when (< i lim) 
                      (foo2 i 0) 
                      (foo (+ i 1)))))
             (foo2 (lambda (i j)
                     (when (and (< j lim)(not (= i j)))
                       (foo3 i j)
                       (foo2 i (+ j 1)))))
             (foo3 (lambda (i j) 
                     ;;(format #t "tying ~a ~a ~%" i j)
                     (let* ((icord (vector-ref data i))
                            (jcord (vector-ref data j))
                            (ix (first icord))
                            (iy (second icord))
                            (jx (first jcord))
                            (jy (second jcord))
                            (score 0))                       
                       (when #t ;;(and (< ix jx)(< iy jy))
                     (letrec ((bar (lambda (z)
                                     (when (and (not (= z i))
                                                (not (= z j))
                                                (< z lim))
                                       (let* ((zcord (vector-ref data z))
                                              (zx (first zcord))
                                              (zy (second zcord)))
                                         ;; are points collinear 
                                         (when (collinear ix iy jx jy zx zy)
                                           (format #t "(~a ~a ~a ~a ~a ~a)~%"
                                                   ix iy jx jy zx zy)
                                           (set! score (+ 1 score)))
                                         (bar (+ z 1)))))))
                       (bar 0)
                       (when (> score best-score)
                         (set! best-score score)
                         (set! best (list ix iy jx jy)))))))))
      (foo 0)
      (list 'best best 'best-score best-score)
      )))
                     

;; collinear-data three points 
(define c-data 
  '(
    (9763 11457 10289 11293 10026 11375)
    (10582 10876 10324 11290 10453 11083)
    (9853 11464 9673 11450 9763 11457)
    (10643 11301 10521 10451 10582 10876)
    (9540 11515 10166 11413 9853 11464)
    (10021 10783 10453 11083 10237 10933)
    (10425 10579 10617 10323 10521 10451)
    (10138 11138 10014 11672 10076 11405)
    (10223 11487 10641 11369 10432 11428)
    (9933 11067 10109 10499 10021 10783)
    (10021 11300 10199 11036 10110 11168)
    (10089 11472 9939 11872 10014 11672)
    (9990 11010 9442 11224 9716 11117)
    (9629 11996 10249 11748 9939 11872)
    (9484 12242 9774 11750 9629 11996)
    (10079 11523 10099 11421 10089 11472)
    (9849 11434 9217 11678 9533 11556)
    (9249 11241 9635 11207 9442 11224)
    (9249 11241 9990 11010 10237 10933)
    (10623 10150 10611 10548 10617 10349)
    (10570 11561 10712 11177 10641 11369)
    (10004 11647 9808 11191 9906 11419)
    (10941 11390 11159 11354 11050 11372)
    (10261 11264 10265 11570 10263 11417)
    (9848 11071 9810 11435 9829 11253)
    (10036 11400 9768 11888 9902 11644)
    (10089 11181 9739 11685 9914 11433)
    (9711 10787 12053 15471 10079 11523)
    (10524 11556 10490 11578 10507 11567)
    (9646 11856 9902 11644 9774 11750)
    (11214 15749 11258 16401 11236 16075)
    (9721 11632 9757 11738 9739 11685)
    (10463 11137 10507 11567 10485 11352)
    (10827 10289 10009 10081 10418 10185)
    (10827 10289 10081 11781 10263 11417)
    (9306 12195 9662 12289 9484 12242)
    (13204 15801 12986 15835 13095 15818)
    (10037 11504 9583 11366 9810 11435)
    (10051 10736 9929 11284 9990 11010)
    (9481 11257 9829 11253 9655 11255)
    (10284 11409 9914 11433 10099 11421)
    (10409 11845 9749 11201 10079 11523)
    (11432 11556 10524 11556 9533 11556)
    (9680 11229 9936 11153 9808 11191)
    (10630 10917 11090 11639 10860 11278)
    (11068 11579 11090 11639 10617 10349)
    (10035 10060 9983 10102 10009 10081)
    (11213 16268 11089 16256 11151 16262)))




(define (any-more)
  (letrec ((foo (lambda (xs)
                (cond 
                 ((null? xs) #f)
                 (#t (let ((triple (car xs)))
                      (foo2 (cdr xs) triple)
                      (foo (cdr xs)))))))
           (foo2 (lambda (xs triple)
                 (cond 
                  ((null? xs) #f)
                  (#t (let ((triple2 (car xs)))
                        (foo3 triple triple2)
                        (foo2 (cdr xs) triple))))))
           (foo3 (lambda (triple1 triple2)
                 (let* ((x1 (list-ref triple1 0))
                        (y1 (list-ref triple1 1))
                        (x2 (list-ref triple1 2))
                        (y2 (list-ref triple1 3))
                        (x3 (list-ref triple1 4))
                        (y3 (list-ref triple1 5))
                        ;; 
                        (x4 (list-ref triple2 0))
                        (y4 (list-ref triple2 1))
                        (x5 (list-ref triple2 2))
                        (y5 (list-ref triple2 3))
                        (x6 (list-ref triple2 4))
                        (y6 (list-ref triple2 5)))
                   (when (and (collinear x1 y1 x2 y2 x4 y4) 
                              (collinear x1 y1 x2 y2 x5 y5) 
                              (collinear x1 y1 x2 y2 x6 y6) 
                              ;; 1-3
                              (collinear x1 y1 x3 y3 x4 y4) 
                              (collinear x1 y1 x3 y3 x5 y5) 
                              (collinear x1 y1 x3 y3 x6 y6) 
                              ;; 2-3
                              (collinear x2 y2 x3 y3 x4 y4) 
                              (collinear x2 y2 x3 y3 x5 y5) 
                              (collinear x2 y2 x3 y3 x6 y6))
                     (format #t "colinear found ~a~%" 
                             (list x1 y1 x2 y2 x3 y3 x4 y4 x5 y5 x6 y6)))))))
    (foo c-data)))


(define-syntax swap! 
  (syntax-rules () 
    ((_ a b) (let ((tmp a))
               (set! a b)
               (set! b tmp)))))

;; (let ((a 1)(b 2))
;;   (swap! a b)
;;   (list a b))

(define-syntax same-point 
  (syntax-rules () 
    ((_ t1 t2 x y x2 y2) (when (and (= x x2)(= y y2))                     
                           (format #t "same point ~a ~a : ~a ~a : ~a : ~a~%" x y x2 y2 t1 t2)))))

  

;; any share a point ? 
(define (any-share)
  (letrec ((foo (lambda (xs)
                (cond 
                 ((null? xs) #f)
                 (#t (let ((triple (car xs)))
                      (foo2 (cdr xs) triple)
                      (foo (cdr xs)))))))
           (foo2 (lambda (xs triple)
                 (cond 
                  ((null? xs) #f)
                  (#t (let ((triple2 (car xs)))
                        (foo3 triple triple2)
                        (foo2 (cdr xs) triple))))))
           (foo3 (lambda (t1 t2)
                 (match (append t1 t2)
                   ((x1 y1 x2 y2 x3 y3 x4 y4 x5 y5 x6 y6)
                                        
                    (same-point t1 t2 x1 y1 x4 y4) 
                    (same-point t1 t2 x1 y1 x5 y5) 
                    (same-point t1 t2 x1 y1 x6 y6) 

                    (same-point t1 t2 x2 y2 x4 y4) 
                    (same-point t1 t2 x2 y2 x5 y5) 
                    (same-point t1 t2 x2 y2 x6 y6) 

                    (same-point t1 t2 x3 y3 x4 y4) 
                    (same-point t1 t2 x3 y3 x5 y5) 
                    (same-point t1 t2 x3 y3 x6 y6) 
                    )))))                    
    (foo c-data)))
                  


;; (foreach some-list fn)
(define-syntax foreach 
  (syntax-rules ()
    ((_ xs fn) (letrec ((foo (lambda (rs)
                               (cond
                                ((null? rs) #f)
                                (#t (let ((hd (car rs)))
                                      (fn hd)
                                      (foo (cdr rs))))))))
                 (foo xs)))))

;; (foreach some-list fn)
(define-syntax foreach-tail 
  (syntax-rules ()
    ((_ xs fn) (letrec ((foo (lambda (rs)
                               (cond
                                ((null? rs) #f)
                                (#t (let ((hd (car rs)))
                                      (fn hd (cdr rs))
                                      (foo (cdr rs))))))))
                 (foo xs)))))


(define (unique-pts x1 y1 x2 y2 x3 y3)
  (and (not (and (= x1 x2) (= y1 y2)))
       (not (and (= x1 x3) (= y1 y3)))
       (not (and (= x2 x3) (= y2 y3)))))
       



;; find most popular north-west line x1 y1 should be 
(define (experiment1)
  (let ((out-count 100))
  (foreach-tail c-data 
                (lambda (t1 c-tail)                    
                  (match t1 
                    ((x1 y1 x2 y2 x3 y3) 
                     (assert (collinear x1 y1 x2 y2 x3 y3))
                     (foreach-tail c-tail (lambda (t2 d-tail)
                                            (when (not (equal? t1 t2))
                                              (match t2 
                                                ((x4 y4 x5 y5 x6 y6)
                                                 (when (and 
                                                        ;; (unique-pts x1 y1 x2 y2 x4 y4)
                                                        ;; (unique-pts x1 y1 x3 y3 x4 y4)
                                                        (collinear x1 y1 x2 y2 x4 y4)
                                                        (collinear x2 y2 x3 y3 x4 y4))
                                                   (format #t "~a ~a collinear on pt4~%" t1 t2)
                                                   ;; 
                                                   )
                                                 (when (and 
                                                        ;; (unique-pts x1 y1 x2 y2 x5 y5)
                                                        ;; (unique-pts x1 y1 x3 y3 x5 y5)
                                                        (collinear x1 y1 x2 y2 x5 y5)
                                                        (collinear x2 y2 x3 y3 x5 y5))
                                                   (format #t "~a ~a collinear on pt5~%" t1 t2)
                                                   ;; 
                                                   )
                                                 (when (and 
                                                        ;; (unique-pts x1 y1 x2 y2 x6 y6)
                                                        ;; (unique-pts x1 y1 x3 y3 x6 y6)
                                                        (collinear x1 y1 x2 y2 x6 y6)
                                                        (collinear x2 y2 x3 y3 x6 y6))
                                                   (format #t "~a ~a collinear on pt6~%" t1 t2)
                                                   ;; 
                                                   
                                                   ))))))))))))


                                       
(define (experiment2)
  (let ((out-count 100))
  (foreach-tail c-data 
                (lambda (t1 c-tail)                    
                  (match t1 
                    ((x1 y1 x2 y2 x3 y3) 
                     (assert (collinear x1 y1 x2 y2 x3 y3))
                     (set! out-count (+ 1 out-count))
                     (with-output-to-file (format #f "out~a.dat" out-count)
                       (lambda ()
                         (format #t "# out~a.dat -  this is plot data for part 2~%" out-count)
                         (format #t "~a ~a~%" x1 y1)
                         (format #t "~a ~a~%" x2 y2)
                         (format #t "~a ~a~%" x3 y3)))))))))


                         ;; (letrec ((foo (lambda (xs)
                         ;;                 (cond 
                         ;;                  ((null? xs) #f)
                         ;;                  (#;TODO:  (let* ((triplet (car xs))
                         ;;                                   (x (second triplet))
                         ;;                                   (y (third triplet)))
                         ;;                              (format #t "~a ~a~%" x y)
                         ;;                              (foo (cdr xs))))))))
                         ;;   (foo pts)
                         ;;   (format #t "~%")))))

(define-syntax insert!
  (syntax-rules ()
    ((_ s a) (when (not (member s a)) (set! a (cons s a))))))
    
(import (chicken base))
(import (srfi-132))
;;(import (srfi-95)) ;; no srfi-95

(define (find-all-variables in)
  (let* ((all '())
         (pos (positions in))
         (dist (distances in))
         (between (betweens in)))
    (foreach pos (lambda (p)
                   (match p 
                     ((sym x y) 
                      ;;(format #t "~a found~%" sym)
                      (insert! sym all)
                      ))))
    (foreach dist (lambda (p)
                   (match p 
                     ((sym sym2 x y) 
                      ;;(format #t "~a ~a found~%" sym sym2)
                      (insert! sym all)
                      (insert! sym2 all)
                      ))))
    (foreach between (lambda (p)
                       (match p 
                         ((sym sym2 sym3) 
                          (insert! sym all)
                          (insert! sym2 all)
                          (insert! sym3 all)                          
                          ;;(format #t "~a ~a ~a found~%" sym sym2 sym3)
                          ))))
    ;;(list-sort string<? all)
    (list-sort string<? (map symbol->string all))
    ))

    
;; ;; displacement rule 
;; ; Example constraint: B is 3 units right and 1 unit down from A
;; (assert (= Bx (+ Ax 3)))
;; (assert (= By (- Ay 1)))



(define (run2)
  (with-output-to-file "part2.smt2"
    (lambda ()
  (let* ((input (read-file "../input.txt")))
    ;; linear logic header 
    (format #t "; aoc2026 day07 solve using z3~%")
    (format #t "; set logic some linear algebra declaration~%(set-logic QF_LIA)~%")
    ;; declare all variables 
    (format #t "; declare all variables~%")
    (foreach (find-all-variables input) 
             (lambda (s)
               (format #t "(declare-const ~ax Int)~%" s)
               (format #t "(declare-const ~ay Int)~%" s)
               ))
    ;; absolute positions 
    (format #t "; absolute positions~%")
    (foreach (positions input) 
             (lambda (p)
               (match p 
                 ((s x y) 
                  (format #t "(assert (= ~ax ~a))~%" s x)
                  (format #t "(assert (= ~ay ~a))~%" s y)))))
    ;; displacement rules 
    (format #t "; displacement rules ~%")
    (foreach (distances input) 
             (lambda (p)
               (match p 
                 ((s s2 x y) 
                  (format #t "(assert (= ~ax (+ ~ax ~a)))~%" s s2 x)
                  (format #t "(assert (= ~ay (+ ~ay ~a)))~%" s s2 y)
                  ))))

    ;; midpoint formula
    (format #t ";; midpoint 
; A is between B and C 
; Reusable helper: point A is exact midpoint of B and C
(define-fun midpoint ((ax Int) (ay Int)
                      (bx Int) (by Int)
                      (cx Int) (cy Int)) Bool
  (and (= (* 2 ax) (+ bx cx))
       (= (* 2 ay) (+ by cy))))
    ")

    ;; midpoint rules 
    (format #t "; midpoint rules ~%")
    (foreach (betweens input) 
             (lambda (p)
               (match p 
                 ((s s2 s3) 
                  (format #t "(assert (midpoint ~ax ~ay ~ax ~ay ~ax ~ay))~%"
                          s s s2 s2 s3 s3)
                  ))))


    ;; footer 
    (format #t "~%;; check satisfiability and print location of X 
(check-sat)
(get-value (Xx Xy))
  ")

    #t))))
    
    ;; dump all positions input 

(define (run3)
  (with-output-to-file "part2c.smt2"
    (lambda ()
  (let* ((input (read-file "../input.txt")))
    ;; linear logic header 
    (format #t "; aoc2026 day07 solve using z3~%")
    (format #t "; set logic some linear and real algebra declaration~%(set-logic QF_LIRA)~%")
    ;; declare all variables 
    (format #t "; declare all variables~%")
    (foreach (find-all-variables input) 
             (lambda (s)
               (format #t "(declare-const ~ax Real)~%" s)
               (format #t "(declare-const ~ay Real)~%" s)
               ))
    ;; absolute positions 
    (format #t "; absolute positions~%")
    (foreach (positions input) 
             (lambda (p)
               (match p 
                 ((s x y) 
                  (format #t "(assert (= ~ax ~a))~%" s (inexact x))
                  (format #t "(assert (= ~ay ~a))~%" s (inexact y))))))
    ;; displacement rules 
    (format #t "; displacement rules ~%")
    (foreach (distances input) 
             (lambda (p)
               (match p 
                 ((s s2 x y) 
                  (format #t "(assert (= ~ax (+ ~ax ~a)))~%" s s2 (inexact x))
                  (format #t "(assert (= ~ay (+ ~ay ~a)))~%" s s2 (inexact y))
                  ))))

    ;; midpoint formula3
    (format #t ";; midpoint 
; A is between B and C 
; Reusable helper: point A is exact midpoint of B and C
(define-fun midpoint ((ax Real) (ay Real)
                      (bx Real) (by Real)
                      (cx Real) (cy Real)) Bool
  (and (= (* 2.0 ax) (+ bx cx))
       (= (* 2.0 ay) (+ by cy))))
    ")

    ;; midpoint rules 
    (format #t "; midpoint rules ~%")
    (foreach (betweens input) 
             (lambda (p)
               (match p 
                 ((s s2 s3) 
                  (format #t "(assert (midpoint ~ax ~ay ~ax ~ay ~ax ~ay))~%"
                          s s s2 s2 s3 s3)
                  ))))


    ;; footer 
    (format #t "~%;; check satisfiability and print location of X 
(check-sat)
(get-value (Xx Xy))~%
  ")

    #t))))

    
;; changed Int to Real using text editor on smt2 file , forgot to change all Int to Real in run3 !
;; fixed !! -- (run3)  now produces part2c.smt2  , which z3 can now solve correctly !! ah , breathe ..
;;
;; sat
;; ((Xx 12465.0)
;;  (Xy 15292.0))
;; try coordinate 12465,15292
;; answer accepted !! ..............

;; curiously z3 now refuses to find the answer any more and says unsat , even though it did find the answer before
;; compiler bugs??


;; ;; recode entire problem into z3 microsoft solver lazy                     
;; (define (experiment3)
;;   
;;     (letrec ((foo (lambda (s1 s2 progress)
;;                     (cond 
;;                      ((and (null? s1) (not progress)) "done - no progress made" knowns)
;;                      ((and (null? s1) progress) "go again" (foo s2 '() #f))
;;                      (#t (let ((rule (car s1)))
;;                            (cond 
;;                             ((= (length rule) 3) ;; (A B C)  A is between B and C
;;                              (let ((a (first rule))(b (second rule))(c (third rule)))
;;                                ;; is a already known ? if so discard rule + pass progress
;;                                ;; if kb kc both known - we can enter position of a
;;                                (cond 
;;                                 ((find-known a knowns) (foo (cdr s1) s2 progress))
;;                                 (#t (let ((kb (find-known b knowns))
;;                                           (kc (find-known c knowns)))
;;                                       (cond 
;;                                        ((and kb kc) (let ((kbx (second kb))(kby (third kb))
;;                                                           (kcx (second kc))(kcy (third kc)))
;;                                                       (format #t "discovered ~a position ~%" a)
;;                                                       (set! knowns 
;;                                                         (cons (list a (/ (+ kbx kcx) 2)
;;                                                                     (/ (+ kby kcy) 2))
;;                                                               knowns))
;;                                                       ;; definitive progress + discard rule
;;                                                       (foo (cdr s1) s2 #t)))
;;                                        (#t 
;;                                         ;; no progress for this rule yet
;;                                         (foo (cdr s1) (cons (car s1) s2) progress))))))))
;;                             ((= (length rule) 4) ;; distance from (A B X Y)
;;                              (let ((a (first rule))(b (second rule))(x (third rule))(y (fourth rule)))
;;                                ;; if a is already known ? if so discard rule + pass progress
;;                                ;; if b is known - we can enter position of a 
;;                                (cond 
;;                                 ((find-known a knowns) (foo (cdr s1) s2 progress))
;;                                 (#t (let ((kb (find-known b knowns)))
;;                                       (cond
;;                                        (kb (let ((kbx (second kb))(kby (third kb)))
;;                                              (set! knowns (cons (list a (+ kbx x) (+ kby y)) knowns))
;;                                              (format #t "discovered ~a position ~%" a)
;;                                              ;; definitive progress + discard rule
;;                                              (foo (cdr s1) s2 #t)))
;;                                        (#t 
;;                                         ;; no progress for this rule yet
;;                                         (foo (cdr s1) (cons (car s1) s2) progress)
;;                                         )))))))
;;                             (#t (error "bad")))))))))
;;       (foo s1 s2 progress))))
  





                       

