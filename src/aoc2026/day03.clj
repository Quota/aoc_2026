(ns aoc2026.day03
  (:require
    [clojure.string :as str]
    [aoc2026.util :as util]))

;;; Day 3: Foggy Forest

(defn parse-line
  [line]
  (reduce-kv (fn[cols c tree]
               (if (= \# tree)
                 (conj cols c)
                 cols))
             #{}
             line))

(defn parse-input
  "Returns input as map with :size (a number) and :trees, a map of rows to
  column sets (each existing location is a tree).
  Example: {:size 141, :tree {1 #{1 3 10}, 4 #{0, 17, 28}, ...}}"
  [& [input]]
  (let [lines (->> (or input (util/get-input *ns*))
                   (str/split-lines)
                   vec)]
    {:size (count lines)
     :trees
     (reduce-kv (fn[rows r line]
                  (let [cols (parse-line (vec line))]
                    (if (seq cols)
                      (assoc rows r cols)
                      rows)))
                {}
                lines)}))

;; part 1

(defn square?
  "Returns if there is a tree square at [r c] of given size.
  The point [r c] itself is expected to already be a tree."
  [trees r c square-size]
  (if (not (pos? square-size))
    (throw (ex-info "square-size must be >0" {:r r :c c :square-size square-size})))
  (let [r' (+ r square-size)
        c' (+ c square-size)]
    (boolean
      (and (get-in trees [r c'])
           (get-in trees [r' c])
           (get-in trees [r' c'])))))

(defn squares-at-row-col
  "Returns the number of tree squares at [r c]."
  [trees trees-size r c]
  (let [end (min (- trees-size r) (- trees-size c))]
    (loop [len 1
           res 0]
      (if (<= len end)
        (do
          (recur (inc len)
                 (if (square? trees r c len) (inc res) res)))
        res))))

(defn squares-in-row
  "Returns the number of tree squares in the given row."
  [trees trees-size r]
  (if-let [row (trees r)]
    (reduce (fn[sum c] (+ sum (squares-at-row-col trees trees-size r c)))
            0
            row)
    0))

(defn squares-in-world
  "Returns the number of tree squares in the whole world."
  [trees trees-size]
  (reduce
    (fn[acc r]
      (+ acc (squares-in-row trees trees-size r)))
    0
    (keys trees)))

(defn part-1
  []
  (let [{:keys [size trees]} (parse-input)]
    (squares-in-world trees size)))

;; part 2

(defn part-2
  []
  (->> (parse-input)
       count))

(comment
  (set! *warn-on-reflection* true)
)
