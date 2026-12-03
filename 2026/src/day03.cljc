(ns day03
  (:require
    [clojure.set :as set]
    [clojure.string :as str]))

(defn parse-grid [input]
  (into #{}
        (for [[line y] (mapv vector (str/split-lines input) (range))
              [ch x] (mapv vector line (range))
              :when (= \# ch)]
          [x y])))

(defn square [x y size]
  #{[x y]
    [(+ size x) y]
    [x (+ size y)]
    [(+ size x) (+ size y)]})

(defn squares [x y size]
  (for [da (range size)
        :let [db (- size da)]]
    #{[x y]
      [(+ x da) (+ y db)]
      [(- (+ x da) db) (+ y da db)]
      [(- x db) (+ y da)]}))

(defn part1 [input]
  (let [grid (parse-grid input)
        max-x (apply max (mapv first grid))
        max-y (apply max (mapv second grid))]
    (count (for [[x y] grid
                 size (range 1 (inc (min (- max-x x) (- max-y y))))
                 :when (set/subset? (square x y size) grid)]
             nil))))

(defn part2 [input]
  (let [grid (parse-grid input)
        max-x (apply max (mapv first grid))
        max-y (apply max (mapv second grid))]
    (count (for [[x y] grid
                 size (range 1 (inc (+ (- max-x x) (- max-y y))))
                 square (squares x y size)
                 :when (set/subset? square grid)]
             nil))))

