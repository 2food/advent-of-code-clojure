(ns advent-of-code-clojure.2026.day-3
  (:require [advent-of-code-clojure.inputs :as inputs]
            [advent-of-code-clojure.utils :as utils]))

(def input
  (->> (inputs/get-input-for-this-day)
       (inputs/lines)
       (mapv vec)))

(def tree-coords
  (->> (utils/all-coords input)
       (filter (fn [[x y]] (= \# (utils/get-coord input x y))))
       (into (sorted-set-by (fn [x y] (compare (vec (rseq x)) (vec (rseq y))))))))

(def sparse-map
  {:x (update-vals (group-by first tree-coords) #(mapv last %))
   :y (update-vals (group-by last tree-coords) #(mapv first %))})

(def example-input
  (->> "....#..\n.......\n#......\n.......\n......#\n.......\n..#...."
       (inputs/lines)
       (mapv vec)))

(def example-tree-coords
  (->> (utils/all-coords input)
       (filter (fn [[x y]] (= \# (utils/get-coord example-input x y))))
       (into (sorted-set-by (fn [x y] (compare (vec (rseq x)) (vec (rseq y))))))))

(def example-sparse-map
  {:x (update-vals (group-by first example-tree-coords) #(mapv last %))
   :y (update-vals (group-by last example-tree-coords) #(mapv first %))})

;; Part 1

(defn squares-for-top-left [sm [x y]]
  (let [horizontal-xs (remove #(= % x) (get-in sm [:y y]))
        vertical-ys   (remove #(= % y) (get-in sm [:x x]))]
    (keep (fn [hx]
            (let [hdiff (- hx x)]
              (some (fn [vy]
                      (let [vdiff (- vy y)]
                        (and (= hdiff vdiff)
                             (some #(= % vy) (get-in sm [:x hx]))
                             #{[x y]
                               [hx y]
                               [hx vy]
                               [x vy]})))
                    vertical-ys)))
          horizontal-xs)))

(comment

  (->> example-tree-coords
       (mapcat #(squares-for-top-left example-sparse-map %))
       (set)
       (count))

  (time (->> tree-coords
             (mapcat #(squares-for-top-left sparse-map %))
             (set)
             (count)))

  (count tree-coords)

  ; Answer = 331

  )

;; Part 2


(comment

  (time
    (loop [remaining tree-coords
           squares   #{}]
      (if (empty? remaining)
        (count squares)
        (let [[x y] (first remaining)
              rem (disj remaining [x y])]
          (recur rem
                 (into squares
                       (keep (fn [[ax ay]]
                               (let [adiff      [(- ax x) (- ay y)]
                                     bdiff      [(- (second adiff)) (first adiff)]
                                     bcoord     [(+ x (first bdiff)) (+ y (second bdiff))]
                                     last-coord [(+ x (first adiff) (first bdiff))
                                                 (+ y (second adiff) (second bdiff))]]
                                 (when (and (not= [ax ay] bcoord)
                                            (contains? rem bcoord)
                                            (contains? rem last-coord))
                                   #{[x y]
                                     [ax ay]
                                     last-coord
                                     bcoord})))
                             rem)))))))

  ; Too high: 1370

  ; Answer = 1369

  )

