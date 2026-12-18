(ns advent-of-code-clojure.2026.day-4
  (:require [advent-of-code-clojure.inputs :as inputs]
            [clojure.string :as str]))

(def input
  (->> (inputs/get-input-for-this-day)
       (inputs/lines)))

(def example-input
  (->> "rgbrgbrgbr\n?rv\no??v???y\n??bg?v??\n??b?????\n???"
       (inputs/lines)))

;; Part 1

(defn ->pattern [s] (re-pattern (str/replace s #"\?" ".")))

(defn match [sa sb]
  (let [res (map (fn [a b]
                   (cond
                     (= a b) a
                     (and (= \? a) (not= \? b)) b
                     (and (= \? b) (not= \? a)) a
                     :else nil))
                 sa
                 sb)]
    (when (every? some? res)
      (str/join res))))

(defn candidate-repeats [substr s]
  (let [matches (map #(match substr %)
                     (partition-all (count substr) s))]
    (when (every? some? matches)
      matches)))

(defn merge-matches [matches]
  (reduce (fn [s match]
            (if (empty? s)
              (reduced nil)
              (let [res (str/join (map (fn [a b]
                                         (cond
                                           (= a b) a
                                           (and (= \? a) (not= \? b)) b
                                           (and (= \? b) (not= \? a)) a))
                                       s
                                       (str match (subs s (count match)))))]
                (if (not= (count s) (count res))
                  (reduced nil)
                  res))))
          matches))

(defn find-repeating-patterns [barcode]
  (keep
    (fn [n]
      (when-let [matches (candidate-repeats (subs barcode 0 n) barcode)]
        (when-let [merged-match (merge-matches matches)]
          (when (candidate-repeats merged-match barcode)
            merged-match))))
    (range 1 (inc (count barcode)))))

(defn smallest-repeating-pattern [barcode]
  (str/replace (first (find-repeating-patterns barcode)) "?" "r"))

(comment
  (time (smallest-repeating-pattern "o??v???y"))
  (time (smallest-repeating-pattern "??bg?v??"))
  (time (smallest-repeating-pattern "??b?????"))
  (time (smallest-repeating-pattern "???"))

  (->> example-input
       (map smallest-repeating-pattern)
       (map count)
       (reduce +))

  (->> input
       (map smallest-repeating-pattern)
       (map count)
       (reduce +))

  ; Answer = 7862

  )

;; Part 2


(comment

  (smallest-repeating-pattern "rro???g?g?????r???????g???yy?v?o???vb?g???y??v?or????r?o????????r??v?r")

  (count (smallest-repeating-pattern (str/join input)))

  ; Answer = 1749

  )

