(ns aoc2026.day01
  (:gen-class))

(defn greet
  "Callable entry point to the application."
  [data]
  (println (str "Hello, " (or (:name data) "World") "!")))

(defn -main
  "I don't do a whole lot ... yet."
  [& args]
  (greet {:name (first args)}))


;; user> (require 'aoc2026.day01 :reload)
;; nil
;; user> (aoc2026.day01/greet "world")
;; Hello, World!
;; nil
;; user> (aoc2026.day01/greet {:name "fred"})
;; Hello, fred!
;; nil


