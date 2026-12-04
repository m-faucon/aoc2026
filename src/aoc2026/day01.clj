(ns aoc2026.day01
  (:require [aoc2026.util :as util]
            [clojure.string :as str]))

(defn result
  [part]
  (->> (util/slurp-input)
       (str/split-lines)
       (map parse-long)
       (frequencies)
       (sort-by val ({1 > 2 <} part))
       (take 3)
       (map key)
       (reduce *)))

(comment
  (result 1)
  (result 2))
