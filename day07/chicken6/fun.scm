

;; chicken-6 
;; (import chicken
(import (chicken process-context))
;; Get the current working directory (returns a string)
;;(current-directory)
;;(change-directory "day07/chicken6")

(import (chicken io))
(import (chicken format))
(import (srfi 1))
(import (srfi 13))
(import (chicken string))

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

