(ns day02
  (:require [clojure.string :as str]))

(def start-position \r)
(def order "roygbv")

(def distance
  (memoize
    (fn [a b]
      (let [d (- (str/index-of order b)
                 (str/index-of order a))]
        (if (pos? d)
          d
          (+ (count order) d))))))

(defn max-dist-ordering
  ([positions]
   (lazy-seq (cons start-position (max-dist-ordering start-position (set positions)))))

  ([cursor positions]
   (when (seq positions)
     (let [next (apply max-key #(distance cursor %) positions)]
       (lazy-seq (cons next (max-dist-ordering next (disj positions next))))))))

(defn part1
  [input]
  (->> (str start-position (str/trim input))
       (partition 2 1)
       (mapv #(apply distance %))
       (reduce + 0)))

(defn part2 [input]
  (let [freq (frequencies (str/trim input))
        self-dist (update-vals freq #(* (dec %) (count order)))]
    (->> (max-dist-ordering (keys freq))
         (partition 2 1)
         (mapv (fn [[a b]] (+ (distance a b) (self-dist b))))
         (reduce + 0))))
