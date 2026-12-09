(ns day09
  (:require
    [clojure.string :as str]))

(defn- parse-grid [input]
  (into {}
        (for [[y line] (map vector (range) (str/split-lines input))
              [x ch] (map vector (range) line)]
          [[x y] ch])))

(defn- neighbours [grid [x y]]
  (->> [[x (inc y)]
        [x (dec y)]
        [(inc x) y]
        [(dec x) y]]
       (mapv (fn [pos] [pos (grid pos)]))))

(defn- neighbour-type [[my-x my-y] [[ox oy] ch]]
  (let [d [(- my-x ox) (- my-y oy)]]
    (cond
      (= \. ch) :empty
      (and (= [-1 0] d) (#{\7 \J \-} ch)) :in
      (and (= [1 0] d) (#{\F \L \-} ch)) :in
      (and (= [0 -1] d) (#{\L \J \|} ch)) :in
      (and (= [0 1] d) (#{\7 \F \|} ch)) :in
      :else :wall)))

(defn- connect-to [[my-x my-y] [[[ax ay]] [[bx by]]]]
  (let [d (sort [[(- my-x ax) (- my-y ay)]
                 [(- my-x bx) (- my-y by)]])]
    (case d
      [[-1 0] [1 0]] \-
      [[0 -1] [0 1]] \|
      [[-1 0] [0 1]] \L
      [[0 1] [1 0]] \J
      [[-1 0] [0 -1]] \F
      [[0 -1] [1 0]] \7)))

(defn- cell-score [[[x y] ch]]
  (* (+ 1 (* 1000N x) y)
     (case ch
       \| 2
       \- 3
       \F 5
       \7 7
       \L 11
       \J 13
       0)))

(defn- score [grid]
  (->> grid
       (mapv cell-score)
       (reduce + 0)))

(defn- fill-corners [grid]
  (let [max-x (apply max (mapv (comp first first) grid))
        max-y (apply max (mapv (comp second first) grid))]
    (->> [[[0 0] \F]
          [[0 max-y] \L]
          [[max-x 0] \7]
          [[max-x max-y] \J]]
         (into grid))))

(defn- fill-neighbours [grid]
  (loop [grid grid
         queue (->> grid
                    (remove (fn [[_ ch]] (= \. ch)))
                    (mapcat (fn [[pos _]] (neighbours grid pos)))
                    (filter (fn [[_ ch]] (= \. ch)))
                    (into #{}))]
    (if (empty? queue)
      grid

      (let [[pos :as current] (first queue)
            queue (disj queue current)
            {empties :empty walls :wall ins :in}
              (->> (neighbours grid pos)
                   (group-by #(neighbour-type pos %)))]
        (if (or (= 2 (count ins)) (= 2 (count walls)))
          (recur
            (assoc grid pos (connect-to pos (concat ins empties)))
            (into queue empties))
          (recur grid queue))))))

(defn part1 [input]
  (-> input
      parse-grid
      fill-corners
      fill-neighbours
      score))

(defn part2 [input])
