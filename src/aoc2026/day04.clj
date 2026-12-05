(ns aoc2026.day04
  (:require
   [aoc2026.util :as util]
   [clojure.string :as str]))

(defn index-i-ok?
  [barcode n i]
  (-> (into #{}
            (map (vec barcode))
            (range i (count barcode) n))
      (disj \?)
      count
      (<= 1)))

(defn exists-length-n?
  [barcode n]
  (every? (partial index-i-ok? barcode n) (range n)))

(defn shortest-length
  [barcode]
  (some (fn [n] (when (exists-length-n? barcode n) n))
        (range 1 (inc (count barcode)))))

(comment
  (->> (util/slurp-input)
       (str/split-lines)
       (map shortest-length)
       (reduce +))
  (->> (util/slurp-input)
       (str/split-lines)
       (str/join)
       shortest-length))
