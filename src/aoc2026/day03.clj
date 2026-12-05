(ns aoc2026.day03
  (:require
    [clojure.string :as str]
    [aoc2026.util :as util]))

;;; Day 3: Foggy Forest

(defn parse-line
  "Returns a seq with the column numbers of all trees in the given line."
  [line]
  (reduce-kv (fn[nums c type] (if (= \# type) (conj nums c) nums))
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
     :trees (reduce-kv (fn[rows r line]
                         (let [cols (parse-line (vec line))]
                           (if (seq cols)
                             (assoc rows r cols)
                             rows)))
                       {}
                       lines)}))

;; part 1

(defn tree-points?
  "Returns if all the given `[r c]`s are trees."
  [trees rcs]
  (every? #(get-in trees %) rcs))

(defn grid-squares
  "Returns 1 if there is a tree square at [r c] of given size, otherwise 0.
  The point [r c] itself is expected to already be a tree."
  [trees r c square-size]
  (let [r' (+ r square-size), c' (+ c square-size)]
    (if (tree-points? trees [[r c'] [r' c] [r' c']])
      1 0)))

(defn squares-at-row-col
  "Returns the number of tree squares at [r c]."
  [sq-count-fn trees-size r c]
  (loop [len 1, res 0]
    ; for grid-aligned squares len only need to go to (trees-size - (min r c))
    ; but for any squares we need the maximum possible size here.
    (if (<= len trees-size)
      (do
        (recur (inc len)
               ; (use type-hint to avoid reflexion warning)
               (let [^long sq-count (sq-count-fn r c len)]
                 (+ res sq-count))
               ))
      res)))

(defn squares-in-row
  "Returns the number of tree squares in the given row."
  [sq-count-fn trees trees-size r]
  (if-let [row (trees r)]
    (reduce (fn[sum c]
              (+ sum (squares-at-row-col sq-count-fn trees-size r c)))
            0
            row)
    0))

(defn squares-in-world
  "Returns the number of tree squares in the whole world, using the given
  function to count tree squares at one [r c] and with one side length."
  [sq-count-fn trees trees-size]
  (reduce
    (fn[acc r]
      (+ acc (squares-in-row sq-count-fn trees trees-size r)))
    0
    (keys trees)))

(defn part-1
  []
  (let [{:keys [size trees]} (parse-input)]
    (squares-in-world (partial grid-squares trees) trees size)))

;; part 2

(def vector-fan
  "Returns a seq of vectors from [len 0] turning clockwise until [1 (len-1)]."
  (memoize
    (fn
      [len]
      (for [i (range len 0 -1)]
        [i (- len i)]))))

(defn calc-corners
  "Returns the (other 3) corners of the square at [r c] with
  the 'top' side described by the vector [x y]."
  [r c [x y]]
  (let [[x9 y9] (turn-qcw x y)]
    [; [r c] don't need the starting point
     [(+ r y)   (+ c x)]
     [(+ r x y) (-> c (+ x) (- y))]
     [(+ r x)   (- c y)]]))

(defn any-squares
  "Returns the number of tree squares at [r c] with given side length.
  Any rotations are checked (not only grid-aligned squares)."
  [trees r c square-size]
  (->> (vector-fan square-size) ; -> ([l, 0] [l-1, 1] [l-2, 2] .. [1, l-1])
       (map #(calc-corners r c %)) ; -> ([[r c], [r' c'], ..], [[r1 c1], ..])
       (filter #(tree-points? trees %)) ; -> ([[..], ..], [..])
       count))

(defn part-2
  []
  (let [{:keys [size trees]} (parse-input)]
    (squares-in-world (partial any-squares trees) trees size)))

(comment
  (set! *warn-on-reflection* true)
)
