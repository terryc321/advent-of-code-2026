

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

(define (read-lines path)
  (with-input-from-file path
    (lambda ()
      (let loop ((lines '()))
        (let ((line (read-line)))
          (if (eof-object? line)
              (reverse lines)
              (loop (cons line lines))))))))

(define input (read-lines "../input.txt"))

(import (chicken string))

;; split lines by spaces 
(define input2 (map (lambda (line) (string-split line)) input))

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

