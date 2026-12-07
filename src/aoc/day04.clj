(ns aoc.day04
  (:require
   [clojure.string :as str]
   [aoc.runner :as aoc]
   [clojure.math.combinatorics :as combo]))

(def letters (vec "roygbv"))

(defn- matches? [p x]
  (or (= p \?) (= p x)))

(defn- good-barcode? [pattern sample]
  (every? true? (map matches? pattern (take (count pattern) (cycle sample)))))

(defn- find-generator [pattern]
  (first (filter (partial good-barcode? pattern)
                 (mapcat (partial combo/selections (take (max (count letters) (count pattern)) (cycle letters))) (range 1 (inc (count pattern)))))))

(defn part-1 [input]
  (->> input
       str/split-lines
       (map str/trim)
       (map find-generator)
       (map count)
       (reduce + 0)))

(defn find-generator-length
  [pattern])

(comment
  (part-1 nil)

  (find-generator "?rv")
  (find-generator "???")
  (find-generator "o??v???y")
  (find-generator "??bg?v??")
  (find-generator "b?gogyvg")
  (combo/selections letters 2)

  (aoc/run-day 4))
