(ns advent-of-code-clojure.2026.day-1
  (:require [advent-of-code-clojure.inputs :as inputs]))

(def input
  (->> (inputs/get-input-for-this-day)
       (inputs/lines)
       (mapv parse-long)))

;; Part 1


(comment
  (->> (frequencies input)
       (sort-by second)
       (take-last 3)
       (map first)
       (reduce *))

  ; Answer = 225441216

  )

;; Part 2


(comment

  (->> (frequencies input)
       (sort-by second)
       (take 3)
       (map first)
       (reduce *))

  ; Answer = 62025920
  )

