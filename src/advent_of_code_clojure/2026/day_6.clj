(ns advent-of-code-clojure.2026.day-6
  (:require [advent-of-code-clojure.inputs :as inputs]
            [clojure.math :as math]))

(defn parse-input [s]
  (->> s
       (inputs/lines)
       (mapcat #(let [[a & bs] (map parse-long (re-seq #"\d+" %))]
                  (for [b bs]
                    {a #{b}
                     b #{a}})))
       (apply merge-with into)))

(def input
  (->> (inputs/get-input-for-this-day)
       (parse-input)))

(def example-input
  (->> "7-8\n6-9,8\n1-4,6\n5-7,6,2\n9-2,4\n3-1\n8-3"
       (parse-input)))

;; Part 1


(defn edge? [m num]
  (< (count (get m num)) 4))

(defn steps-to-edge [m]
  (loop [steps (into {} (for [e (filter (partial edge? m) (keys m))]
                          [e 0]))]
    (if (= (set (keys m)) (set (keys steps)))
      steps
      (recur (merge steps
                    (into {} (mapcat (fn [[k v]]
                                       (for [n (remove steps (get m k))]
                                         [n (inc v)]))
                                     steps)))))))

(comment

  (remove (partial edge? example-input) (keys example-input))

  (remove (partial edge? input) (keys input))

  (steps-to-edge example-input)
  (apply max-key second (steps-to-edge input))

  ; Answer = 770

  )

;; Part 2


(comment

  )

