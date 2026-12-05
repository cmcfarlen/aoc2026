(ns aoc.runner
  "Day runner"
  (:require [clojure.java.io :as io]))

(defn- require-day
  "Require the given day ns and return it"
  [n]
  (let [ns-sym (symbol (format "aoc.day%02d" n))]
    (require ns-sym)
    (find-ns ns-sym)))

(defn- load-input [n]
  (slurp (io/resource (format "inputs/day%02d.txt" n))))

(defn- load-sample [n]
  (slurp (io/resource (format "inputs/day%02d-sample.txt" n))))

(defn- run-part [day-ns part input]
  (if-let [f (ns-resolve day-ns (symbol (str "part-" part)))]
    (let [result (f input)]
      (println "Part " part ": " result)
      result)
    (println "Part " part " is not implemented")))

(defn run-day [day]
  (try
    (let [day-ns (require-day day)
          input (load-input day)]
      (println (format "---- Day %02d ---" day))
      [(run-part day-ns 1 input)
       (run-part day-ns 2 input)])
    (catch Exception e
      (println "run-day error " (.getMessage e))
      (.printStackTrace e))))

(defn run-sample [day part]
  (try
    (let [day-ns (require-day day)
          input (load-sample day)]
      (println (format "---- Day %02d (sample) ---" day))
      (run-part day-ns part input))
    (catch Exception e
      (println "run sample error " (.getMessage e))
      (.printStackTrace e))))

(defn -main
  [& args]
  (if-let [day (some-> args first parse-long)]
    (run-day day)
    (println "Usage: pass the day to run")))

(comment
  (ns-resolve (require-day 2) (symbol "part-1"))
  (io/resource "foo")
  (+ 1 2)
  (count (load-input 2))

  (run-day 1))
