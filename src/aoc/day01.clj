(ns aoc.day01
  (:require [clojure.string :as str]
            [aoc.runner :as aoc]))

(defn parse-input [input]
  (map parse-long (str/split-lines input)))

(defn part-1 [input]
  (->> (parse-input input)
       frequencies
       (sort-by second >)
       (take 3)
       (map first)
       (reduce * 1)))

(defn part-2 [input]
  (->> (parse-input input)
       frequencies
       (sort-by second)
       (take 3)
       (map first)
       (reduce * 1)))

(comment
  (aoc/run-day 1)
  (first (aoc/run-sample 1 2)))
