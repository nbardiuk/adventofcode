(ns day06
  (:require
    [clojure.set :as set]
    [clojure.string :as str]))


(defn parse-grid [input]
  (->> (for [line (str/split-lines input)
             :let [[from & tos] (->> line
                                     (re-seq #"\d+")
                                     (mapv parse-long))]
             to tos]
         [from to])
       (reduce (fn [m [a b]]
                 (-> m
                     (update a (fnil conj []) b)
                     (update b (fnil conj []) a)))
         {})))

(defn distance [grid a b]
  (loop [queue (mapv (fn [node] [node 1]) (grid a))
         seen #{a}]
    (if (empty? queue)
      0
      (let [[node distance] (peek queue)
            queue (pop queue)
            next (->> (grid node)
                      (remove seen)
                      (mapv (fn [n] [n (inc distance)])))]
        (if (= b node)
          distance
          (recur (into next queue)
                 (into seen (mapv first queue))))))))

(defn circle [grid radius a]
  (loop [queue (mapv (fn [node] [node 1]) (grid a))
         seen #{a}
         result #{}]
    (if (empty? queue)
      result
      (let [[node distance] (peek queue)
            queue (pop queue)
            next (->> (grid node)
                      (mapv (fn [n] [n (inc distance)]))
                      (remove (fn [[n d]] (or (seen n) (< radius d))))
                      (into []))]
        (recur (into next queue)
               (into seen (mapv first queue))
               (if (= radius distance)
                 (conj result node)
                 result))))))

(defn coord-circle
  [[x y] radius]
  (->> (for [dx (range (inc radius))
             :let [dy (- radius dx)]]
         [[(+ x dx) (+ y dy)]
          [(+ x dx) (- y dy)]
          [(- x dx) (+ y dy)]
          [(- x dx) (- y dy)]])
       (mapcat identity)
       (into #{})))

(defn part1 [input]
  (let [grid (parse-grid input)
        corners (->> grid
                     (filter (fn [[_ vals]] (= 2 (count vals))))
                     (mapv first))
        side (min (distance grid (first corners) (second corners))
                  (distance grid (first corners) (last corners)))]
    (->> corners
         (mapv #(circle grid side %))
         (reduce set/intersection)
         first)))

(defn candidate-locations
  [grid anchors node]
  (->> anchors
       (mapv (fn [[a loc]] (coord-circle loc (distance grid a node))))
       (reduce set/intersection)))

(defn part2 [input anchors node]
  (let [grid (parse-grid input)]
    (loop [queue (set/difference
                   (set (keys grid))
                   (into #{node} (keys anchors)))
           anchors anchors]
      (let [[loc & rest] (candidate-locations grid anchors node)]
        (if (empty? rest)
          loc
          (let [new-anchor (first queue)
                [loc & rest] (candidate-locations grid anchors new-anchor)]
            (recur
              (disj queue new-anchor)
              (if (empty? rest)
                (assoc anchors new-anchor loc)
                anchors))))))))
