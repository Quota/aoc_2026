(ns aoc2026.day02
  (:require
    [clojure.string :as str]
    [aoc2026.util :as util]))

;;; Day 2: Fulminating Farmland

(def color-number
  {\r 0 \o 1 \y 2 \g 3 \b 4 \v 5})

(defn parse-input
  "Returns input as seq of color numbers (r=0, o=1, y=2, ...)."
  []
  (->> (util/get-input *ns*)
       (str/trim)
       (map color-number)))

(defn calc-distance
  "Returns the distance from from to to."
  [[from to]]
  (let [d (- to from)]
    (cond-> d
      (not (pos? d)) (+ 6))))

;; part 1

(defn part-1
  []
  (->> (parse-input)
       ; input are targets only, for `partition` to also capture the first
       ; transition we also need the starting point 0 (=red)
       (cons 0)
       (partition 2 1)
       (map calc-distance)
       (reduce +)))

;; part 2

(defn part-2
  "Max distance is maximizing jumps to the same color, resulting in single
  jumps to 'almost' the same colors (i.e. the colors just before).
  So calculate how many same-color jumps we have (and sum up their multiples
  of 6, the same-color-distance). Then calculate how many 'almost same'
  color jumps are remaining and add them with their distance, too."
  []
  (let [freq (->> (parse-input)
                  (cons 0)
                  (frequencies))
        ; all same color jumps, e.g.: r->r + v->v + ...
        same-color-dists (->> (vals freq)
                              ; distance to same colors is always 6
                              ; (`dec` instead of creating partitions)
                              (map #(* 6 (dec %)))
                              (reduce +))
        ; all previous colors jumps, e.g.: r->v + v->y + ...
        ; (note: may skip colors if they dont exist in the input)
        prev-color-dists (->> (keys freq)
                              ; (first color is always red, need red to be 6)
                              (replace {0 6})
                              ; for max distance between colors:
                              (sort >)
                              (partition 2 1)
                              (map calc-distance)
                              (reduce +))]
    (+ same-color-dists prev-color-dists)))

(comment
  (+ (* 6 134) ; red (0)
     5 ; red->violet
     (* 6 (dec 132)) ; violet (5)
     5 ; violet->blue
     (* 6 (dec 163)) ; blue (4)
     5 ; blue->green
     (* 6 (dec 273)) ; green (3)
     4 ; green->orange (no yellows)
     (* 6 (dec 232))) ; yellow (1)

  (set! *warn-on-reflection* true)
)
