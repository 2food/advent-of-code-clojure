(ns advent-of-code-clojure.utils
  (:require [clojure.math :as math]))

(defn reapply [fun ntimes start]
  (reduce (fn [res _] (fun res)) start (range ntimes)))

; Matrix stuff

(defn all-coords [m]
  (let [xrange (range 0 (count (first m)))
        yrange (range 0 (count m))]
    (for [x xrange y yrange]
      [x y])))

(defn get-coord [m x y]
  (nth (nth m y nil) x nil))

(defn north [[x y]] [x (dec y)])
(defn north-east [[x y]] [(inc x) (dec y)])
(defn east [[x y]] [(inc x) y])
(defn south-east [[x y]] [(inc x) (inc y)])
(defn south [[x y]] [x (inc y)])
(defn south-west [[x y]] [(dec x) (inc y)])
(defn west [[x y]] [(dec x) y])
(defn north-west [[x y]] [(dec x) (dec y)])

(def cardinal-4 [north east south west])
(def cardinal-8 [north north-east east south-east south south-west west north-west])

(defn get-neighbours* [cardinal-directions m x y]
  (->> [x y]
       ((apply juxt cardinal-directions))
       (remove #(= [x y] %))
       (filter (fn [[x y]] (get-coord m x y)))
       (set)))

(defn get-neighbours-4 [m x y] (get-neighbours* cardinal-4 m x y))
(defn get-neighbours-8 [m x y] (get-neighbours* cardinal-8 m x y))

(defn transpose [m]
  (apply mapv vector m))

(defn flip-hor [m]
  (mapv (comp vec rseq) m))

(defn flip-ver [m]
  (vec (rseq m)))

(defn rotate-clockwise [m]
  (flip-hor (transpose m)))

(defn rotate-counter-clockwise [m]
  (flip-ver (transpose m)))

(defn something [pred coll] (some #(and (pred %) %) coll))

(defn out-of-bounds? [m [x y]]
  (or (not (< -1 x (count (first m))))
      (not (< -1 y (count m)))))

(defn distance
  "General euclidean distance between two n-dimension points"
  [a b]
  (->> (map -
            (map rationalize a)
            (map rationalize b))
       (map #(* % %))
       (reduce +)
       (math/sqrt)))


(defn permutations
  "Permutations of coll of length n without repetition"
  [n coll]
  (loop [n     n
         perms (mapv vector coll)]
    (cond
      (= n 0) []
      (= n 1) perms
      :else (recur (dec n)
                   (vec (mapcat (fn [p] (->> coll
                                             (remove (set p))
                                             (mapv (fn [el] (conj p el)))))
                                perms))))))

(defn permutations-r
  "Permutations of coll of length n with repetition"
  [n coll]
  (loop [n     n
         perms (mapv vector coll)]
    (cond
      (= n 0) []
      (= n 1) perms
      :else (recur (dec n)
                   (vec (mapcat (fn [p] (mapv (fn [el] (conj p el)) coll))
                                perms))))))
