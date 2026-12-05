(ns aoc2026.day05
  (:require
   [aoc2026.util :as util]
   [clojure.string :as str]))

(defn parse-op
  [s]
  (cond
    (= "oct" s)       {:op :oct}
    (= "bksp" s)      {:op :bksp}
    (= \* (first s))  {:op :* :args [(second s)]}
    (= \/ (first s))  {:op :/ :args [(second s)]}
    (= \- (second s)) {:op :replace :args [(first s) (get s 3)]}
    :else             {:op :append :args [(first s)]}))

(defn parse
  [input]
  (->> (re-seq #"\[([^\[\]]+)\]" input)
       (map second)
       (map parse-op)))

(defmulti apply-op*
  (fn [_ op _] op))

(defn apply-op
  [x {:keys [op args]}]
  (apply-op* x op args))

(defmethod apply-op* :oct
  [x _ _]
  (parse-long (format "%o" x)))

(defmethod apply-op* :bksp
  [x _ _]
  (let [s (str x)
        res (subs s 0 (dec (count s)))]
    (if (seq res)
      (parse-long res)
      0)))

(defmethod apply-op* :*
  [x _ [arg]]
  (* x (Character/digit arg 10)))

(defmethod apply-op* :/
  [x _ [arg]]
  (long (/ x (Character/digit arg 10))))

(defmethod apply-op* :replace
  [x _ [c1 c2]]
  (parse-long (str/replace (str x) c1 c2)))

(defmethod apply-op* :append
  [x _ [arg]]
  (parse-long (str x arg)))

(defn triples
  [xs]
  (for [x xs y xs z xs] [x y z]))

(comment
  (->> (parse (util/slurp-input))
       triples
       (map (fn [triple]
              (reduce apply-op 0 triple)))
       distinct
       (reduce +)))

;; part2

(defn explore
  [instructions]
  (loop [done #{}
         in-progress #{0}]
    (if-let [current (first in-progress)]
      (let [discovered (->> (map (fn [op] (apply-op current op))
                                 instructions)
                            (filter (fn [x] (<= (count (str x)) 4)))
                            (remove done)
                            (remove in-progress))]
        (recur (conj done current)
               (into (disj in-progress current)
                     discovered)))
      done)))

(comment
  (->> (explore (parse (util/slurp-input)))
       (reduce +)))
