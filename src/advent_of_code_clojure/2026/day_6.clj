(ns advent-of-code-clojure.2026.day-6
  (:require [advent-of-code-clojure.inputs :as inputs]
            [advent-of-code-clojure.utils :as utils]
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


(defn edge? [g id]
  (< (count (get g id)) 4))

(defn steps-to-edge [g]
  (loop [steps (into {} (for [id (filter (partial edge? g) (keys g))]
                          [id 0]))]
    (if (= (set (keys g)) (set (keys steps)))
      steps
      (recur (merge steps
                    (into {} (mapcat (fn [[ida v]]
                                       (for [idb (remove steps (get g ida))]
                                         [idb (inc v)]))
                                     steps)))))))

(comment

  (remove (partial edge? example-input) (keys example-input))

  (remove (partial edge? input) (keys input))

  (steps-to-edge example-input)
  (apply max-key second (steps-to-edge input))

  ; Answer = 770

  )

;; Part 2

(defn corner? [g id]
  (< (count (get g id)) 3))

(defn corners [g]
  (filter (partial corner? g) (keys g)))

(defn some-edge [g]
  (let [corner (first (corners g))]
    (loop [current corner
           line    []]
      (if (and (corner? g current) (not= corner current))
        (conj line current)
        (let [next (some (fn [id] (and (edge? g id)
                                       (not (.contains line id))
                                       id))
                         (get g current))]
          (recur next (conj line current)))))))

(defn some-matrix [g]
  (let [top-edge (some-edge g)]
    (loop [visited (set top-edge)
           matrix  [top-edge]]
      (if (= visited (set (keys g)))
        matrix
        (let [next-line (mapv (fn [id] (some (fn [other-id] (and (not (visited other-id)) other-id))
                                             (get g id)))
                              (last matrix))]
          (recur (into visited next-line)
                 (conj matrix next-line)))))))

(defn matrix-candidates [g]
  (let [cand      (some-matrix g)
        rotations #{cand
                    (utils/rotate-clockwise cand)
                    (nth (iterate utils/rotate-clockwise cand) 2)
                    (nth (iterate utils/rotate-clockwise cand) 3)}]
    (into rotations
          (concat (map utils/flip-hor rotations)))))


(defn find-elem [m el]
  (some (fn [[x y]] (and (= el (utils/get-coord m x y))
                         [x y]))
        (utils/all-coords m)))

(comment

  (some-edge example-input)

  (def candidates (matrix-candidates input))

  (def winner (let [one-cands     (mapv (fn [cand] (find-elem cand 1)) candidates)
                    two-cands     (mapv (fn [cand] (find-elem cand 2)) candidates)
                    three-cands   (mapv (fn [cand] (find-elem cand 3)) candidates)
                    proper-coords [[47 30]
                                   [29 59]
                                   [56 35]]]
                (some (fn [idx] (and (= (mapv -
                                              (nth proper-coords 0)
                                              (nth one-cands idx))
                                        (mapv -
                                              (nth proper-coords 1)
                                              (nth two-cands idx))
                                        (mapv -
                                              (nth proper-coords 2)
                                              (nth three-cands idx)))
                                     {:m    (nth (vec candidates) idx)
                                      :diff (mapv -
                                                  (nth proper-coords 0)
                                                  (nth one-cands idx))}))
                      (range (count candidates)))))

  (mapv +
        (find-elem (:m winner) 2026)
        (:diff winner))

  ; Answer = 45,53

  )

