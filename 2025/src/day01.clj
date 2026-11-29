(ns day01
  (:require [clojure.edn :as edn]
            [clojure.string :as str]))


(def start 50)
(def clock 99)

(defn clock-add [clock a b] (mod (+ a b) (inc clock)))

(defn parse-input
  [input]
  (->> (-> input
           (str/replace "L" "-")
           (str/replace "R" "+"))
       (str/split-lines)
       (mapv edn/read-string)))

(defn part1
  [input]
  (->> (parse-input input)
       (reductions (partial clock-add clock) start)
       (filter zero?)
       count))


(defn part2
  [input]
  (->> (parse-input input)
       (reduce (fn [[pos zeros] n]
                 (let [q (abs (quot (+ pos n) (inc clock)))
                       z (cond (< 0 (+ pos n) clock) 0
                               (and (not (zero? pos)) (neg? n)) (+ 1 q)
                               :else q)]
                   [(clock-add clock pos n) (+ zeros z)]))
         [start 0])
       second))
