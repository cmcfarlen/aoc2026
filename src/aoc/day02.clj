(ns aoc.day02
  (:require
   [clojure.string :as str]
   [aoc.runner :as aoc]))

(def distances
  (into {} (for [[a & rest] (take 6 (partition 7 (cycle "roygbv")))
                 [b dist] (map vector rest (range 1 7))]
             [[a b] dist])))

(defn part-1 [input]
  (reduce (fn [[p ttl] mv]
            [mv (+ ttl (distances [p mv]))]) [\r 0] (str/trim input)))

(defn part-2 [input]
  (let [moves (frequencies (str/trim input))
        input' (str/join (mapcat
                          #(repeat (moves %1 0) %1) "rvbgyo"))]
    (part-1 input')))

(comment
  (part-1 "roygbv")
  (part-1 "vbgyor")
  (part-1 "vvvvvv")

  (part-2 "vrvbvg")
  (part-2 "groovyyoyo")
  (part-2 "roygbvroygbvroygbv")

  (aoc/run-day 2))
