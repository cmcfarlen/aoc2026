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

(defn print-grid [{:keys [data]}]
  (doseq [row data]
    (println data)))

(defn- square-spots [[x y] [dx dy]]
  [[x y]
   [(+ x dx) (+ y dy)]
   [(- (+ x dx) dy) (+ y dy dx)]
   [(- x dy) (+ y dx)]])

(defn part-1 [input]
  (let [{:keys [width height data]} (parse-input input)
        coords (for [y (range height)
                     x (range width)]
                 [x y])
        sample (fn [[x y]]
                 (get-in data [y x]))
        tree? (fn [pt]
                (= \# (sample pt)))
        square? (fn [[a b c d]]
                  (and (tree? a)
                       (tree? b)
                       (tree? c)
                       (tree? d)))
        count-square (fn [[x _ :as pt]]
                       (when (tree? pt)
                         (let [xs (- width x)]
                           (->> (range 1 xs)
                                (map #(square-spots pt [%1 0]))
                                (map square?)
                                (filter identity)
                                count))))]
    (reduce + (keep count-square coords))))

(defn part-2 [input]
  (let [{:keys [width height data]} (parse-input input)
        coords (for [y (range height)
                     x (range width)]
                 [x y])
        sample (fn [[x y]]
                 (get-in data [y x]))
        tree? (fn [pt]
                (= \# (sample pt)))
        square? (fn [[a b c d]]
                  (and (tree? a)
                       (tree? b)
                       (tree? c)
                       (tree? d)))
        all-squares (fn [[x y :as pt]]
                      (for [xs (range 1 (- width x))
                            ys (range (- height y))]
                        (square-spots pt [xs ys])))
        count-squares (fn [pt]
                        (when (tree? pt)
                          (->> pt
                               all-squares
                               (map square?)
                               (filter identity)
                               count)))]
    (reduce + 0 (keep count-squares coords))))

(comment
  (part-2
   "#...#
.....
.....
.....
#...#")

  (part-2 ".#...
....#
.....
#....
...#.")

  (part-2 "#######
#######
#######
#######
#######
#######
#######")

  (part-1 "#.#.#
.....
#.#.#
.....
#.#.#")

  (part-1 "#####
#####
#####
#####
#####")

  (let [g (part-2 ".#...
 ....#
 .....
 #....
 ...#.")]
    (print-grid g))

  (aoc/run-day 3))
