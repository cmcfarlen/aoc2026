(ns aoc.day06
  (:require [clojure.string :as str]
            [aoc.runner :as aoc]))

(defn parse-input [input]
  (->> input
       str/split-lines
       (map  #(->> (str/split % #"-|,")
                   (map parse-long)))
       (mapcat (fn [[a & bs]] (map (partial vector a) bs)))))

(defn- other [[a b] x]
  (if (= a x)
    b
    (when (= b x)
      a)))

(defn- cardinality [x graph]
  (into {} (filter #(= x (count (second %))) graph)))

(def trace-state (atom []))

(defn trace
  ([v]
   (swap! trace-state conj v)
   v)
  ([v msg]
   (swap! trace-state conj [v msg])
   v))

(defn trace-reset! []
  (reset! trace-state []))

(defn part-1 [input]
  (let [edges (parse-input input)
        nodes (into #{} (flatten edges))
        graph (into {} (for [n nodes]
                         [n (into [] (keep #(other % n) edges))]))
        edges-of (fn [n]
                   (mapv (partial vector n) (graph n)))

        corners (cardinality 2 graph)
        edges (cardinality 3 graph)
        insides (cardinality 4 graph)
        corner? corners
        edge? edges
        inside? insides
        other-edge (fn [from to]
                     (when-let [e (edges to)]
                       (first (remove #(or (= from %) (inside? %)) e))))
        edge-for (fn [a b]
                   (some (fn [[e es]]
                           (when (and (some #{a} es) (some #{b} es))
                             e)) edges))
        inside-edge (fn [e]
                      (first inside? (edges e)))
        edge-seq (fn v [corner along]
                   (lazy-seq
                    (if (edge? along)
                      (cons corner
                            (v along (other-edge corner along)))
                      (list corner along))))

        ;; a - b
        ;; |   |
        ;; c - x
        other-corner (fn [a b c]
                       (first
                        (concat
                         (keep (fn [[x ns]]
                                 (when (and (not= x a)
                                            (some #{b} ns)
                                            (some #{c} ns))
                                   x)) graph))))

        ;;
        ;;  1 - 2 - 3 - 4 - 5
        ;;  |   |   |   |   |
        ;;  6 - 7 - 8 - 9 - a
        ;;  |   |   |   |   |
        ;;  b - c - d - e - f
        ;;  |   |   |   |   |
        ;;  g - h - i - j - k
        inner-seq (fn v [row-above e]
                    (when e
                      (let [[a & rest] row-above
                            b (first rest)]
                        (trace (format "inner-seq %s %d" (into [] row-above) e))
                        #_(list a b e rest (other-corner a b e))
                        (lazy-seq
                         (if-let [c (trace (other-corner a b e) (format "other-corner %d %d %d " a b e))]
                           (cons e
                                 (v rest c))
                           (list e))))))
        row-seq (fn v
                  ([]
                   (let [[c es] (first corners)]
                     (v (edge-seq c (first es)) (second es))))
                  ([row first-edge]
                   (lazy-seq
                    (if-let [next (inner-seq row first-edge)]
                      (cons row
                            (v next (other-edge (first row) first-edge)))
                      (list row)))))
        rows (row-seq)]
    (trace-reset!)

    (first  (drop (quot (count (first rows)) 2) (first (drop (quot (count rows) 2) rows))))
    #_(other-corner 5 6 2)
    #_(insides 9)
    #_(take 3 (row-seq))
    #_(doall (inner-seq (list 7 8 3) 5))
    #_(other-edge 7 5)
    #_[(first corners) edges]
    #_[(edge-seq 7 8) (edge-seq 7 5)]))

(comment
  (trace 42)

  (deref trace-state)

  (= 1 (other [1 2] 2))
  (= 2 (other [1 2] 1))
  (= 2 (other [1 2] 5))

  (aoc/run-day 6)
  (aoc/run-sample 6 1))
