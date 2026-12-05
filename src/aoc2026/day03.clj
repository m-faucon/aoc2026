(ns aoc2026.day03
  (:require
   [clojure.string :as str]
   [aoc2026.util :as util]))

(defn parse
  [input]
  (->> input
       (str/split-lines)
       (mapv (fn [line]
               (into []
                     (keep-indexed
                      (fn [i c] (when (= \# c) i)))
                     line)))))

(defn pairs [xs] (for [x xs y xs :when (< x y)] [x y]))

(defn squares-with-topleft-in-line
  [lines y0]
  (->> (pairs (lines y0))
       (filter (fn [[x0 x1]]
                 (let [dx (- x1 x0)
                       y1 (+ y0 dx)]
                   (and (< y1 (count lines))
                        (let [line (lines y1)]
                          (and (some #{x0} line)
                               (some #{x1} line)))))))

       count))

(comment
  (let [lines (parse (util/slurp-input))]
    (->> (for [j (range (count lines))]
           (squares-with-topleft-in-line lines j))
         (reduce +))))

;; part2

(defn candidates-for-top-left
  [lines y0 x0]
  (for [y1 (range y0 (count lines))
        x1 (lines y1)
        :when (< x0 x1)]
    [[y0 x0] [y1 x1]]))

(defn candidates
  [lines]
  (->> (for [y (range (count lines))
             x (lines y)]
         (candidates-for-top-left lines y x))
       (sequence cat)))

(defn has-square?
  [lines [[y0 x0] [y1 x1]]]
  (let [dx (- x1 x0)
        dy (- y1 y0)
        x2 (- x0 dy)
        y2 (+ y0 dx)
        x3 (+ x2 dx)
        y3 (+ y2 dy)]
    (and (some #{x2} (get lines y2))
         (some #{x3} (get lines y3)))))

(comment
  (let [lines (parse (util/slurp-input))]
    (->> (candidates lines)
         (filter (partial has-square? lines))
         count)))
