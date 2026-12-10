(ns day10
  (:require
    [clojure.string :as str]))

(defn- parse-mazes [input]
  (->> (str/split input #"\n\n")
       (mapv #(into {}
                    (for [[y line] (mapv vector (range) (str/split-lines %))
                          [x ch] (mapv vector (range) line)]
                      [[x y] ch])))))

(def neighbours
  (memoize
    (fn [maze [[x y] :as cursor]]
      (->> [[x (inc y)]
            [x (dec y)]
            [(inc x) y]
            [(dec x) y]]
           (mapv (fn [pos]
                   (let [ch (maze pos)]
                     (if (= \# ch)
                       cursor
                       [pos ch]))))))))

(def robot-bfs
  (memoize
    (fn robot-bfs [maze robot]
      (loop [queue [[robot 0N]]
             seen #{robot}]
        (let [[[_ ch :as cursor] distance] (peek queue)
              queue (pop queue)]
          (if (= \S ch)
            distance
            (let [ns (remove seen (neighbours maze cursor))]
              (recur (into (mapv (fn [r] [r (inc distance)]) ns) queue)
                     (into seen ns)))))))))

(defn part1 [input]
  (reduce *
    (for [maze (parse-mazes input)]
      (reduce +
        (for [robot (filterv (comp #{\@} second) maze)]
          (robot-bfs maze robot))))))


(defn part2 [input]
  (->> (parse-mazes input)
       (mapv
         (fn [maze]
           (let [robots (set (filterv (comp #{\@} second) maze))]
             (loop [layer [robots]
                    distance 0
                    est-dist (* 2 (apply max (mapv #(robot-bfs maze %) robots)))]
               (cond
                 (some #(every? (comp #{\S} second) %) layer) distance
                 (empty? layer) (recur robots 0 (* 2 est-dist))
                 :else (let [ns (->> layer
                                     (mapcat (fn [cursors]
                                               (->> cursors
                                                    (mapv #(neighbours maze %))
                                                    (apply mapv vector)
                                                    (mapv set))))
                                     distinct
                                     (remove (fn [cursors]
                                               (some #(< est-dist (+ distance (robot-bfs maze %)))
                                                     cursors))))]
                         (recur ns
                                (inc distance)
                                est-dist)))))))
       (reduce *)))
