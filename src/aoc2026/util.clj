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
