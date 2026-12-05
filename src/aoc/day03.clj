(ns aoc.day03
  (:require
   [clojure.string :as str]
   [aoc.runner :as aoc]))

(defn parse-input
  [input]
  (let [rows (str/split-lines input)
        width (count (first rows))
        height (count rows)]
    {:width width
     :height height
     :data rows}))

(defn part-1 [input]
  (let [{:keys [width height data]} (parse-input input)
        coords (for [y (range height)
                     x (range width)]
                 [x y])
        sample (fn [[x y]]
                 (get-in data [y x]))
        tree? (fn [pt]
                (= \# (sample pt)))
        square? (fn [[x y] d]
                  (and (tree? [x y])
                       (tree? [(+ x d) y])
                       (tree? [x (+ y d)])
                       (tree? [(+ x d) (+ y d)])))
        count-square (fn [[x _ :as pt]]
                       (when (tree? pt)
                         (let [xs (- width x)]
                           (count (filter identity (map (partial square? pt) (range 1 xs)))))))]
    (reduce + (keep count-square coords))))

#_(defn part-2 [input])

(comment
  (part-1
   "#...#
.....
.....
.....
#...#")

  (try
    (part-1 "#.#.#
.....
#.#.#
.....
#.#.#") (catch Exception e
          (.printStackTrace e)))
  (part-1 "#####
#####
#####
#####
#####")

  (aoc/run-day 3))
