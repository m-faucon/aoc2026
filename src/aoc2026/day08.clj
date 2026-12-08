(ns aoc2026.day08
  (:require
   [clojure.string :as str]
   [aoc2026.util :as u]))

(defn parse
  [input]
  (let [[seed start length]
        (->> (str/split-lines input)
             (map (fn [line] (->> (str/split line #": ") second))))]
    {:seed seed :start (parse-long start) :length (parse-long length)}))

(defn step
  [desired-length s i]
  (let [to-copy (str/reverse (subs s i (inc (* 2 i))))
        res (str s to-copy)]
    (if (<= desired-length (count res))
      (reduced res)
      res)))

(comment (let [{:keys [seed start length]} (parse (u/slurp-input))
               extended (reduce (partial step (+ start length)) seed (range))]
           (subs extended (dec start) (dec (+ start length)))))
