(ns aoc2026.day01
  (:require
    [clojure.string :as str]
    [aoc2026.util :as util]))

;;; Day 1: Dusty Shed

(defn parse-input
  "Returns input as seq of numbers."
  []
  (->> (util/get-input *ns*)
       (str/split-lines)
       (map parse-long)))

;; part 1

(defn top-three-product
  "Returns the product of the 'top' three ids regarding their frequency.
  Use comparator `cmp` to control what 'top' means."
  [cmp ids]
  (->> ids
       (frequencies)
       (sort-by val cmp)
       (take 3)
       (map key)
       (reduce *)))

(defn part-1
  []
  (->> (parse-input)
       ; most frequent ids
       (top-three-product >)))

;; part 2

(defn part-2
  []
  (->> (parse-input)
       ; least frequent ids
       (top-three-product <)))

(comment
  (set! *warn-on-reflection* true)
)
