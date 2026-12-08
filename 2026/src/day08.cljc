(ns day08
  (:require
    [clojure.string :as str]
    [clojure.math :as math]))

(defn parse-input [input]
  (let [[seed start len] (str/split-lines input)
        seed (second (str/split seed #" "))
        start (parse-long (first (re-seq #"\d+" start)))
        len (parse-long (first (re-seq #"\d+" len)))]
    {:seed seed
     :start start
     :len len}))

(defn step
  [index]
  ; step*(step+1)/2 = index
  (long (* 1/2 (dec (math/sqrt (inc (* 8 index)))))))

(defn step-index [step]
  (* step (inc step) 1/2))

(defn- char-at [seed index]
  (if (< index (count seed))
    (nth seed index)
    (let [stp (step (- index (count seed)))
          n (- index (step-index stp))
          step-start (* 2 stp)
          next (+ (count seed) (- step-start n))]
      (recur seed next))))

(defn part1 [input]
  (let [{:keys [seed start len]} (parse-input input)]
    (->> (range start (+ start len))
         (mapv #(char-at seed (dec %)))
         (str/join))))

(defn part2 [input]
  (let [{:keys [seed start len]} (parse-input input)
        start (+ 100000000000000 start)]
    (->> (range start (+ start len))
         (mapv #(char-at seed (dec %)))
         (str/join))))
