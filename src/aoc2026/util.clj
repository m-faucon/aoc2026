(ns aoc2026.util
  (:require
   [clojure.string :as str]))

(defn day
  []
  (->> (str/split (str *ns*) #"\.")
       last
       (re-find #"\d+")))

(defn slurp-input
  []
  (slurp (str "input/day" (day))))

(defn v+ [u v] (mapv + u v))
(defn v- [u v] (mapv - u v))
(defn v* [u k] (mapv (partial * k) u))

(defn take-while-changes
  ([]
   (fn [rf]
     (let [last (volatile! ::never-matches)]
       (fn
         ([] (rf))
         ([acc] (rf acc))
         ([acc x]
          (if (= x @last)
            (reduced acc)
            (do (vreset! last x)
                (rf acc x))))))))
  ([coll]
   (sequence (take-while-changes) coll)))
