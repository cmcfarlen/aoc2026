(ns aoc.day02
  (:require
   [clojure.string :as str]
   [aoc.runner :as aoc]))

(def distances
  {[\r \o] 1
   [\r \y] 2
   [\r \g] 3
   [\r \b] 4
   [\r \v] 5
   [\r \r] 6

   [\o \y] 1
   [\o \g] 2
   [\o \b] 3
   [\o \v] 4
   [\o \r] 5
   [\o \o] 6

   [\y \g] 1
   [\y \b] 2
   [\y \v] 3
   [\y \r] 4
   [\y \o] 5
   [\y \y] 6

   [\g \b] 1
   [\g \v] 2
   [\g \r] 3
   [\g \o] 4
   [\g \y] 5
   [\g \g] 6

   [\b \v] 1
   [\b \r] 2
   [\b \o] 3
   [\b \y] 4
   [\b \g] 5
   [\b \b] 6

   [\v \r] 1
   [\v \o] 2
   [\v \y] 3
   [\v \g] 4
   [\v \b] 5
   [\v \v] 6})

(defn not-nil!
  ([x]
   (not-nil! x "Value was nil!"))
  ([x msg]
   (if (nil? x)
     (throw (ex-info (if (fn? msg) (msg) msg) {:value x}))
     x)))

(defn part-1 [input]
  (reduce (fn [[p ttl] mv]
            [mv (+ ttl (not-nil! (distances [p mv]) #(str "Missing " [p mv] " in distance")))]) [\r 0] (str/trim input)))

#_(defn part-2 [input])

(comment

  (into {} (for [[a & rest] (take 6 (partition 7 (cycle "roygbv")))
                 [b dist] (map vector rest (range 1 7))]
             [[a b] dist]))

  (take 20 (cycle "roygbv"))

  (part-1 "roygbv")
  (part-1 "vbgyor")
  (part-1 "vvvvvv")

  (aoc/run-day 2))
