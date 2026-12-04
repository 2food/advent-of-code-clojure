(ns advent-of-code-clojure.2026.day-2
  (:require [advent-of-code-clojure.inputs :as inputs]
            [clojure.string :as str]))

(def input
  (str/trim (inputs/get-input-for-this-day)))

(def example-input "rybryb")

(def waypoint-pattern "roygbv")
(def waypoints (cycle waypoint-pattern))

;; Part 1

(defn walk-waypoints [program]
  (:distance (reduce (fn [{:keys [distance remaining-waypoints]} next-waypoint]
                       (let [[walked remaining] (split-with #(not= % next-waypoint) (rest remaining-waypoints))]
                         {:distance            (+ distance 1 (count walked))
                          :remaining-waypoints remaining}))
                     {:distance            0
                      :remaining-waypoints waypoints}
                     program)))

(comment
  (walk-waypoints example-input)

  (walk-waypoints input)

  ; Answer = 3930
  )

;; Part 2


(def best-order (into [\r] (reverse (rest waypoint-pattern))))

(defn rearrange [program]
  (sort-by #(.indexOf best-order %) program))

(comment

  (walk-waypoints (rearrange example-input))

  (time (walk-waypoints (rearrange input)))

  ; Answer = 6433
  )

