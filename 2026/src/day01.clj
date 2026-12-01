(ns day01
  (:require [clojure.string :as str]))

(defn parse-input
  [input]
  (->> input
       str/split-lines
       (mapv read-string)))

(defn solution
  [input compare]
  (->> (parse-input input)
       frequencies
       (sort-by second compare)
       (mapv first)
       (take 3)
       (reduce *)))

(defn part1 [input] (solution input >))
(defn part2 [input] (solution input <))
