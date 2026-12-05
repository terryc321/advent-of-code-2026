(ns aoc2026.day01
  (:gen-class)
  (:require [clojure.string :as str]))

(require '[clojure.java.io :as io])
(require '[clojure.string :as str])

;;(add-lib 'criterium/criterium {:mvn/version "0.5.243-ALPHA"})
(require '[criterium.core :as criterium])



(def input-text (str/split-lines (slurp (io/file "../input.txt" ))))
;; (str/split-lines "line 1\nline 2\r\nline 3")
(println input-text)

(def values (map parse-long input-text))

;; get first value 
(first aoc2026.day01/values)

;; its type
(type (first aoc2026.day01/values))

;;(defn unity [x] 1)

(def example-data '(57 57 55 57 76 78 57 45 43 78 43 76 43 78 57 45 57 76
               43 43 76))

;; iterate over a lazy-seq 
(defn iter 
  "iter over lazy seq "
  [seq]
  (loop [s seq
         m {}]    
  (cond
    (empty? s) m     
    :else (let [hd (first s)
                tl (rest s)]
            ;; does m have hd ? -- if so increment
            ;; if not add it as 1 
            (if (contains? m hd) 
              (recur tl (update m hd inc))
              (recur tl (update m hd (fn [x] 1))))))))

(defn most-common [vals]
  (let [h (for [[k v] (iter vals)] (list k v))
        h2 (sort-by second > h)
        h3 (take 3 h2)
        h4 (map first h3)
        h5 (apply * h4)]
    h5))

(defn part1 [] (most-common values))

(defn example1 [] (most-common example-data))

(defn least-common [vals]
  (let [h (for [[k v] (iter vals)] (list k v))
        h2 (sort-by second < h)
        h3 (take 3 h2)
        h4 (map first h3)
        h5 (apply * h4)]
    h5))

(defn part2 [] (least-common values))

(defn example2 [] (least-common example-data))


;; ;; Full statistical benchmark (takes longer due to warm-up/sampling)
;; (criterium/bench (part1))
;; 
;; ;; Faster quick benchmark when iterating on an AoC solution
;; (criterium/quick-bench (part1))

;; (defn greet
;;   "Callable entry point to the application."
;;   [data]
;;   (println (str "Hello, " (or (:name data) "World") "!")))
;; 
;; (defn -main
;;   "I don't do a whole lot ... yet."
;;   [& args]
;;   (greet {:name (first args)}))

;; in development we can inspect the values as we step through code
;; (def h (for [[k v] (iter values)] (list k v)))
;; (def h2 (sort-by second > h))
;; (def h3 (take 3 h2))
;; (def h4 (map first h3))
;; (def h5 (apply * h4))


;; current directory
;; (System/getProperty "user.dir")

;; M-x cider-repl-clear-buffer

;; user> (require 'aoc2026.day01 :reload)
;; nil
;; user> (aoc2026.day01/greet "world")
;; Hello, World!
;; nil
;; user> (aoc2026.day01/greet {:name "fred"})
;; Hello, fred!
;; nil

;; C-u M-x cider-jack-in-clj 
;; /usr/bin/clojure -Sdeps \{\:deps\ \{nrepl/nrepl\ \{\:mvn/version\ \"1.7.0\"\}\ cider/cider-nrepl\ \{\:mvn/version\ \"0.65.0-alpha1\"\}\ refactor-nrepl/refactor-nrepl\ \{\:mvn/version\ \"3.16.0\"\}\}\ \:aliases\ \{\:cider/nrepl\ \{\:main-opts\ \[\"-m\"\ \"nrepl.cmdline\"\ \"--middleware\"\ \"\[refactor-nrepl.middleware/wrap-refactor\,cider.nrepl/cider-middleware\]\"\]\}\}\} -M:cider/nrepl

;;
;; user> (criterium.core/bench (aoc2026.day01/part2) :limit-time-s 300)
;; Estimated time required for full JIT is 79.6s, but limited to 10.0s.
;;   pass `:limit-time-s 79.6` to improve accuracy,
;;   or consider benchmarks at a lower level.
;;                     Elapsed Time: 347 µs  3σ [-4.38 697]  min 244
;; 312967830
;; user> (criterium.core/quick-bench (aoc2026.day01/part2) :limit-time-s 300)
;; Estimated time required for full JIT is 74.8s, but limited to 10.0s.
;;   pass `:limit-time-s 74.8` to improve accuracy,
;;   or consider benchmarks at a lower level.
;;                     Elapsed Time: 335 µs  3σ [141 530]  min 268
;; 312967830
;; user> 
