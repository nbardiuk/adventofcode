(ns day02
  (:require [clojure.string :as str]))

(defn- parse-input
  [input]
  (for [pair (-> input
                 str/trim-newline
                 (str/split #","))]
    (mapv parse-long (str/split pair #"-"))))


(defn part1
  [input]
  (->> (for [[a b] (parse-input input)
             n (range a (inc b))
             :when (re-find #"^(\d+)\1$" (str n))]
         n)
       (reduce +)))


(defn part2
  [input]
  (->> (for [[a b] (parse-input input)
             n (range a (inc b))
             :when (re-find #"^(\d+)\1+$" (str n))]
         n)
       (reduce +)))
