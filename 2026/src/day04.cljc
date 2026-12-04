(ns day04
  (:require
    [clojure.set :as set]
    [clojure.string :as str]))


(defn count-instructions
  [line]
  (let [line-index (->> line
                        (mapv vector (range))
                        (remove (fn [[_ c]] (= \? c)))
                        (reduce (fn [result [i c]]
                                  (update result c (fnil conj []) i))
                          {}))]
    (first
      (for [cycle-length (range (max 1 (count line-index)) (inc (count line)))
            :let [cycle-index (->> (vals line-index)
                                   (mapv (fn [xs] (into #{} (map #(mod % cycle-length)) xs))))
                  unique (count (reduce set/union #{} cycle-index))
                  total (reduce + (mapv count cycle-index))]
            :when (= unique total)]
        cycle-length))))

(defn part1 [input]
  (->> input
       str/split-lines
       (mapv count-instructions)
       (reduce + 0)))

(defn part2 [input]
  (-> input
      (str/replace #"\n" "")
      count-instructions))



