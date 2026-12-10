(ns aoc.day05
  (:require
   [clojure.string :as str]
   [aoc.runner :as aoc]
   [clojure.math.combinatorics :as combo]))

(defn- oct [v]
  (parse-long (format "%o" v)))

(defn- bksp [v]
  (quot v 10))

(defn- divide [a]
  (fn [x]
    (quot x a)))

(defn- append [a]
  (fn [x]
    (+ (* x 10) a)))

(defn- multiply [a]
  (fn [x]
    (* x a)))

(defn- translate [a b]
  (fn [x]
    (-> x str (str/replace a b) parse-long)))

(defn- make-key-fn
  [value]
  (with-meta  (if-let [[_ x] (re-matches #"\*(\d+)" value)]
                (multiply (parse-long x))
                (if-let [[_ x] (re-matches #"\/(\d+)" value)]
                  (divide (parse-long x))
                  (if-let [[_ a b] (re-matches #"(\d+)->(\d+)" value)]
                    (translate a b)
                    (if-let [[_ a] (re-matches #"(\d+)" value)]
                      (append (parse-long a))
                      (cond
                        (= value "oct")
                        oct

                        (= value "bksp")
                        bksp))))) {:label value}))

(defn parse-input [input]
  (-> input
      (subs 1 (- (count input) 2))
      (str/split #"\] \[")))

(defn- select-keys [keys presses]
  (mapv keys presses))

(defn- press-keys [keys]
  (reduce (fn [v k]
            (let [v' (k v)]
              (if (>= v' 10000)
                v
                v'))) 0 keys))

(defn- key-label [k]
  (-> k meta :label))

(defn- key-labels [ks]
  (mapv key-label ks))

(defn- display-presses [ks]
  [(press-keys ks) (key-labels ks)])

(defn part-1 [input]
  (let [keys (into [] (map make-key-fn (parse-input input)))]
    (reduce + 0 (into #{} (for [cnt (range 1 4)
                                picks (combo/selections keys cnt)]
                            (press-keys picks))))))

(defn part-2 [input]
  (let [keys (into [] (map make-key-fn (parse-input input)))]
    (reduce + 0 (into #{} (for [cnt (range 1 (inc (count keys)))
                                picks (combo/selections keys cnt)]
                            (press-keys picks))))))

(comment

  (let [keys (mapv make-key-fn (parse-input "[9] [*9] [/2] [1->9] [oct] [bksp]\n"))]
    [(= 1 (press-keys (select-keys keys  [0 4 5])))
     (= 2 (press-keys (select-keys keys  [0 2 2])))])

  (let [keys (mapv make-key-fn (parse-input "[9] [*9] [/2] [1->9] [oct] [bksp]\n"))]
    (display-presses (select-keys keys  [0 4 5])))

  (part-1 "[9] [*9] [/2] [1->9] [oct] [bksp]\n")
  (part-2 "[9] [*9] [/2] [1->9] [oct] [bksp]\n")

  (format "%o" 123)
  (combo/selections (range 6) 3)
  (oct 123)
  (bksp 144)
  ((divide 4) 41)

  ((append 4) 0)
  ((append 4) 1)

  ((multiply 9) 0)

  ((translate \1 \8) 101)

  (make-key-fn "8")

  (aoc/run-day 5))
