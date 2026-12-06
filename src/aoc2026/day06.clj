(ns aoc2026.day06
  (:require
   [aoc2026.util :as util]
   [clojure.string :as str]))

(defn parse
  [input]
  (->> input
       (str/split-lines)
       (map (fn [line] (->> (re-seq #"\d+" line)
                            (map parse-long))))
       (reduce (fn [acc [k & vs]]
                 (reduce (fn [acc v] (-> (update acc k (fnil conj #{}) v)
                                         (update v (fnil conj #{}) k)))
                         acc vs))
               {})))

(comment
  (def i (parse (util/slurp-input)))
  ;; This is coherent with a full grid
  (->> i (map (comp count val)) frequencies)
  {4 1521, 3 156, 2 4}
  ;; This is a square 41x41. I'll just assume that it's square in the code,
  ;; because if the input is not assumed to be square, but could factored a*b in
  ;; several distinct ways (several rectangle formats to consider), it would be
  ;; more painful : looks like it's not the case
  (count i)
  1681)

;; We can build the grid (or rather one realisation of "the" grid up to
;; orthogonal transforms, which preserve the center anyways) without
;; backtracking. Start with one corner, place it freely. Choose freely how to
;; place its two neighbours. Then it's all forced. Proceed along the diagonal
;; front (the next 3 nodes are placeable, and so on)

(defn initial-choice
  [input]
  (let [topleft (->> input
                     (filter (comp #{2} count val))
                     first
                     key)
        [right-of-topleft down-of-topleft] (vec (input topleft))]
    {:positions {topleft [0 0]
                 right-of-topleft [0 1]
                 down-of-topleft [1 0]}
     :right-of-topleft right-of-topleft
     :down-of-topleft down-of-topleft}))

(defn v+ [u v] (mapv + u v))
(defn v- [u v] (mapv - u v))

(def down [1 0])
(def right [0 1])

(defn place
  [graph positions id]
  (let [known-neighbours (->> (graph id)
                              (keep positions))
        tile (case (count known-neighbours)
               2
               (let [[u v] known-neighbours
                     [right-neighb down-neighb]
                     (if (< (u 0) (v 0))
                       [u v]
                       [v u])]
                 (assert (= (v+ right-neighb down)
                            (v+ down-neighb right))
                         "incoherent 2 neighbours")
                 (v+ right-neighb down))
               1
               (let [[y x :as neighb] (first known-neighbours)]
                 (assert (or (zero? x) (zero? y))
                         "not an edge single neighbour")
                 (if (zero? x)
                   (v+ neighb down)
                   (v+ neighb right)))
               (assert false "not 1 or 2 neighbours"))]
    (assert (not (positions id)) "shouldn't need to assign a node twice")
    (assoc positions id tile)))

(defn place-all
  [graph]
  (let [{:keys [positions right-of-topleft down-of-topleft]}
        (initial-choice graph)]
    (loop [positions positions
           front [right-of-topleft down-of-topleft]]
      (let [new-front (->> (mapcat graph front)
                           (remove positions)
                           (into #{}))
            new-positions (reduce (partial place graph)
                                  positions
                                  new-front)]
        (if (= 1 (count new-front))
          new-positions
          (recur new-positions new-front))))))

(comment
  (let [graph (parse (util/slurp-input))
        n (int (Math/sqrt (count graph)))
        middle (-> n dec (/ 2))]
    (->> (place-all graph)
         (filter (comp #{[middle middle]} val)) first
         key)))

;; part 2

;; We made two choices in part 1, the corner (4 possibilities) and the orientation of the first 2 nodes (2 possibilities). So, there would be 8 other positions. Let's just compute them all from the first one ; or rather, only the positions of the given nodes, needed to choose the correct transform.

(defn flip
  [middle [y x]]
  [y (+ x (* 2 (- middle x)))])

(defn rotate
  [middle [y x]]
  (let [Y (- y middle)
        X (- x middle)
        rotated-Y X
        rotated-X (- Y)
        rotated-y (+ rotated-Y middle)
        rotated-x (+ rotated-X middle)]
    [rotated-y rotated-x]))

(defn transforms
  [middle]
  (let [flip (partial flip middle)
        rotate (partial rotate middle)]
    [identity
     rotate
     (comp rotate rotate)
     (comp rotate rotate rotate)
     flip
     (comp flip rotate)
     (comp flip rotate rotate)
     (comp flip rotate rotate rotate)]))

;; yeah but actually, even though they say only "rotate and flip", there is a
;; translation element as well. Their given coordinates exceed the size ; plus
;; if it was just a linear transform two points would be enough but they give
;; three
;; pff this is annoying

;; so this function not only applies the transform, but also tries to match a
;; translation component as well. It's not just a predicate but returns the
;; translation as well since I'll need it

(defn admissible-transform+translate
  [mine targets f]
  (let [applied (mapv f mine)
        translation (v- (first targets)
                        (first applied))
        translated (mapv (partial v+ translation) applied)]
    (when (= translated targets)
      [f translation])))

(let [graph (parse (util/slurp-input))
      n (int (Math/sqrt (count graph)))
      middle (-> n dec (/ 2))
      base (place-all graph)
      transforms (transforms middle)
      [[f t] :as admissible-transforms+translate]
      (keep (partial admissible-transform+translate
                     ;; I've been using [y, x] so these are reversed from the problem statement
                     [(base 1) (base 2) (base 3)]
                     [[30 47] [59 29] [35 56]])
            transforms)]
  (assert (= 1 (count admissible-transforms+translate))
          "found several candidate transforms")
  (-> (base 2026) f (v+ t)))
