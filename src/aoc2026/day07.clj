(ns aoc2026.day07
  (:require
   [aoc2026.util :as u]
   [clojure.string :as str]))

(defn parse-line
  [line]
  (or (when-let [[_ id x y] (re-find #"([A-Z]+) is at (\d+),(\d+)" line)]
        {:kind :absolute :id id :x (parse-long x) :y (parse-long y)})
      (when-let [[_ id dx dy id-base] (re-find #"([A-Z]+) is ([+\-\d]+),([+\-\d]+) from ([A-Z]+)" line)]
        {:kind :relative :id id :ids [id id-base] :dx (parse-long dx) :dy (parse-long dy) :id-base id-base})
      (when-let [[_ id id-left id-right] (re-find #"([A-Z]+) is between ([A-Z]+) and ([A-Z]+)" line)]
        {:kind :between :id id :ids [id id-left id-right]})
      (assert false "didn't parse")))

(defn parse
  [input]
  (->> input
       (str/split-lines)
       (mapv parse-line)))

;; inefficent and yet instant
(defn useful-ids
  [records]
  (let [by-id (group-by :id records)]
    (->> (iterate (fn [ids]
                    (->> (mapcat (fn [id]
                                   (mapcat (fn [{:keys [ids]}]
                                             (filter some? ids))
                                           (by-id id)))
                                 ids)
                         (into ids)))
                  #{"SHOVEL"})
         (u/take-while-changes)
         last)))

(comment (def i (->> (u/slurp-input)
                     (str/split-lines)
                     (mapv parse-line)))
         ;; this shows an id can have several `:between` records, which is important to note
         (->> (group-by :id i)
              vals
              (map (fn [recs] (->> (map :kind recs) sort)))
              (into #{}))
         ;; ok so only 162 of the records are of any use
         (count (useful-ids i))
         162)

(defn init
  [records]
  (let [ids (useful-ids records)
        records (filter (comp ids :id) records)
        absolute? (comp #{:absolute} :kind)]
    [(->> records
          (filter absolute?)
          (map (juxt :id (juxt :x :y)))
          (into {}))
     (remove absolute? records)]))

(defn exactly-one?
  [pred xs]
  (->> (filter pred xs) count (= 1)))

(defn compute
  [known {:keys [kind ids dx dy]}]
  (let [[new-id new-pos]
        (case kind
          :relative
          (let [[id id-base] ids
                pos (known id)
                pos-base (known id-base)]
            (if pos
              [id-base (u/v- pos [dx dy])]
              [id (u/v+ pos-base [dx dy])]))
          :between
          (let [[id id-left id-right] ids
                [pos pos-left pos-right] (map known ids)]
            (cond
              (not pos)
              [id (u/v* (u/v+ pos-left pos-right) 1/2)]
              (not pos-left)
              [id-left (u/v+ pos (u/v- pos pos-right))]
              (not pos-right)
              [id-right (u/v+ pos (u/v- pos pos-left))])))]
    (assoc known new-id new-pos)))

(defn pass
  [[known records]]
  (reduce (fn [[known records] {:keys [ids] :as record}]
            (if (exactly-one? (complement known) ids)
              [(conj known (compute known record)) records]
              [known (conj records record)]))
          [known []]
          records))

(comment (let [[known _]
               (->> (u/slurp-input)
                    parse
                    init
                    (iterate pass)
                    (u/take-while-changes)
                    last)]
           (known "SHOVEL")))

;; part2

;; ... unfort my algorithm is too dumb
