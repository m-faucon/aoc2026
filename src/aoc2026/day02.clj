(ns aoc2026.day02
  (:require
   [aoc2026.util :as util]))

;; roygbv

;; 012345

(def color->idx
  (->> "roygbv" (map-indexed (fn [i c] [c i])) (into {})))

(defn distance-to-target
  [start target]
  (let [i (color->idx start)
        j (color->idx target)]
    (cond-> (- j i)
      (>= i j) (+ 6))))

(defn total-distance
  [program]
  (->> program
       (reduce (fn [[current total] target]
                 [target (+ total (distance-to-target current target))])
               [\r 0])
       second))

(comment
  (total-distance (util/slurp-input)))

;; part 2

(def sorter
  (->> "rvbgyo" (map-indexed (fn [i c] [c i])) (into {})))

(comment
  (->> (util/slurp-input)
       (sort-by sorter)
       (total-distance)))
