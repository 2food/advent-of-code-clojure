(ns advent-of-code-clojure.2026.day-7
  (:require [advent-of-code-clojure.inputs :as inputs]
            [clojure.math :as math]))

(defn parse-input [s]
  (->> s
       (inputs/lines)
       (mapv (fn [line]
               (or (let [[_ name x y] (re-find #"^(\S+) is at (\d+),(\d+)" line)]
                     (when name
                       [name :at [(parse-long x) (parse-long y)]]))
                   (let [[_ name a b] (re-find #"^(\S+) is between (\S+) and (\S+)" line)]
                     (when name
                       [name :between a b]))
                   (let [[_ name dx dy origin] (re-find #"^(\S+) is ([+|-]\d+),([+|-]\d+) from (\S+)" line)]
                     (when name
                       [name :dist [(parse-long dx) (parse-long dy)] origin]))
                   (throw (ex-info "Cannot parse" {:line line})))))))

(def input
  (->> (inputs/get-input-for-this-day)
       (parse-input)))

(def example-input
  (->> "A is at 10606,13707\nB is +17,-161 from A\nC is -91,+60 from D\nE is at 10379,13888\nG is +0,-0 from H\nSHOVEL is between F and C\nF is at 9960,13817\nD is between E and B"
       (parse-input)))

;; Part 1

(defn midway [[xa ya] [xb yb]]
  (let [minx (min xa xb)
        maxx (max xa xb)
        miny (min ya yb)
        maxy (max ya yb)]
    [(+ minx (math/floor-div (- maxx minx)
                             2))
     (+ miny (math/floor-div (- maxy miny)
                             2))]))

(defn mirror
  "Mirror B over A"
  [[xa ya] [xb yb]]
  [(+ xa (- xa xb))
   (+ ya (- ya yb))])

(defn resolve-dist-clue [known [A _dist [dx dy] B]]
  (cond
    (and (not (known A)) (known B)) {A (mapv + (known B) [dx dy])}
    (and (known A) (not (known B))) {B (mapv - (known A) [dx dy])}))

(defn resolve-between-clue [known [A _between B C]]
  (user/capture-env)
  (cond
    (and (not (known A)) (known B) (known C)) {A (midway (known B) (known C))}
    (and (known A) (not (known B)) (known C)) {B (mirror (known A) (known C))}
    (and (known A) (known B) (not (known C))) {C (mirror (known A) (known B))}))


(defn solve [inp]
  (let [{:keys [at dist between]} (group-by second inp)
        known (into {} (map (fn [[name _at loc]] [name loc])) at)]
    (loop [known         known
           dist-clues    dist
           between-clues between]

      (if-let [[dist-clue dist-new] (some (fn [clue] (when-let [new (resolve-dist-clue known clue)]
                                                       [clue new]))
                                          dist-clues)]
        (recur (merge known dist-new)
               (remove #(= dist-clue %) dist-clues)
               between-clues)

        (if-let [[between-clue between-new] (some (fn [clue] (when-let [new (resolve-between-clue known clue)]
                                                               [clue new])) between-clues)]
          (recur (merge known between-new)
                 dist-clues
                 (remove #(= between-clue %) between-clues))

          known)))))

(comment

  (solve example-input)

  (get (solve input) "SHOVEL")

  ; Answer = 14770,18422
  )

;; Part 2


(comment

  )

