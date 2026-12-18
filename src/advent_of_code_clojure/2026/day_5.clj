(ns advent-of-code-clojure.2026.day-5
  (:require [advent-of-code-clojure.inputs :as inputs]
            [advent-of-code-clojure.utils :as utils]
            [clojure.math :as math]
            [clojure.string :as str]))


(defn parse-input [s]
  (->> (-> (str/trim s)
           (str/replace "[" "")
           (str/replace "]" "")
           (str/split #" "))
       (map (fn [command-str]
              (user/capture-env)
              (or
                (when-let [d (re-matches #"\d" command-str)]
                  [:insert (parse-long d)])
                (when-let [[_ d] (re-matches #"\*(\d)" command-str)]
                  [:* (parse-long d)])
                (when-let [[_ d] (re-matches #"\/(\d)" command-str)]
                  [:/ (parse-long d)])
                (when-let [[_ a b] (re-matches #"(\d)\-\>(\d)" command-str)]
                  [:-> (parse-long a) (parse-long b)])
                (when (= "oct" command-str)
                  [:oct])
                (when (= "bksp" command-str)
                  [:bksp])
                (throw (ex-info (str "Unrecognized command: " command-str) {:command-str command-str})))))))

(def input
  (->> (inputs/get-input-for-this-day)
       (parse-input)))

(def example-input
  (->> "[9] [*9] [/2] [1->9] [oct] [bksp]"
       (parse-input)))

;; Part 1

(defn process-command [num [op & args]]
  (case op
    :insert (parse-long (str num (first args)))
    :* (* num (first args))
    :/ (math/floor-div num (first args))
    :-> (parse-long (str/replace (str num) (str (first args)) (str (second args))))
    :oct (parse-long (Long/toUnsignedString num 8))
    :bksp (if (= 1 (count (str num)))
            num
            (parse-long (str/join (butlast (str num)))))))

(defn process-chain [commands]
  (reduce process-command 0 commands))

(comment
  (process-command 173 [:oct])

  (->> (concat (utils/permutations-r 1 example-input)
               (utils/permutations-r 2 example-input)
               (utils/permutations-r 3 example-input))
       (map process-chain)
       (set)
       (reduce +))


  (->> (concat (utils/permutations-r 1 input)
               (utils/permutations-r 2 input)
               (utils/permutations-r 3 input))
       (map process-chain)
       (set)
       (reduce +))

  ; Answer = 20946
  )

;; Part 2


(comment

  )

