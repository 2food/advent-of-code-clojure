(ns advent-of-code-clojure.2026.day-4
  (:require [advent-of-code-clojure.inputs :as inputs]
            [advent-of-code-clojure.utils :as utils]
            [clojure.string :as str]))

(def input
  (->> (inputs/get-input-for-this-day)
       (inputs/lines)))

(def example-input
  (->> "rgbrgbrgbr\n?rv\no??v???y\n??bg?v??\n??b?????\n???"
       (inputs/lines)))

;; Part 1

(def instruction-chars "roygbv")

(defn can-produce? [instruction barcode]
  (re-matches (re-pattern (str/replace barcode #"\?" "."))
              (str/join (take (count barcode) (cycle instruction)))))

(defn instructions-used [barcode]
  (set (filter #(not= \? %) barcode)))

(defn smallest-instruction [barcode]
  (let [chars (instructions-used barcode)]
    (if (empty? chars)
      [\r]
      (some (fn [n]
              (some #(and (can-produce? % barcode) %) (utils/permutations-r n chars)))
            (range 1 (inc (count barcode)))))))

(comment

  (utils/permutations-r 2 instruction-chars)
  (can-produce? "rgy" "?g?rgy")
  (time (smallest-instruction "?g?rgy"))
  (time (smallest-instruction "o??v???y"))
  (time (smallest-instruction "??bg?v??"))
  (time (smallest-instruction "??b?????"))
  (time (smallest-instruction "???"))

  (->> example-input
       (map smallest-instruction)
       (map count)
       (reduce +))

  (->> input
       (map smallest-instruction)
       (map count)
       (reduce +))

  ; Answer = 7862

  )

;; Part 2


(comment

  )

