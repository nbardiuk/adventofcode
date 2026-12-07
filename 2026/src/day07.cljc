(ns day07
  (:require
    [clojure.set :as set]
    [clojure.string :as str]))

(defn parse-between [line]
  (let [[point _is _between a _and b] (str/split line #"[ ,]")]
    [:between point a b]))

(defn parse-is-at [line]
  (let [[point _is _at x y] (str/split line #"[ ,]")]
    [:is-at point (parse-long x) (parse-long y)]))

(defn parse-is-from [line]
  (let [[point _is dx dy _from other] (str/split line #"[ ,]")]
    [:is-from point (parse-long dx) (parse-long dy) other]))

(defn parse-instruction [line]
  (let [[type] (re-seq #"is at|is [+-]|between" line)]
    (case type
      "between" (parse-between line)
      "is at" (parse-is-at line)
      (parse-is-from line))))

(defn position [defs key]
  (let [[op :as instruction] (defs key)]
    (case op
      :is-at (let [[_is-at _ x y] instruction] [x y])
      :is-from (let [[_is-from _ dx dy other] instruction
                     [ox oy] (position defs other)]
                 [(+ dx ox) (+ dy oy)])
      :between (let [[_between _ a b] instruction
                     [ax ay] (position defs a)
                     [bx by] (position defs b)]
                 [(/ (+ bx ax) 2) (/ (+ by ay) 2)]))))

(defn part1 [input]
  (let [instructions (->> input
                          str/split-lines
                          (mapv parse-instruction))
        defs (update-vals (group-by second instructions) first)]
    (position defs "SHOVEL")))

(defn swap-at [xs a b]
  (assoc xs
    a (xs b)
    b (xs a)))

(defn part2 [input]
  (let [instructions (->> input
                          str/split-lines
                          (mapv parse-instruction))

        index (->> instructions
                   (mapcat (fn [op] (filter string? op)))
                   distinct
                   (sort) ; put X last
                   (map (fn [i v] [v i]) (range))
                   (into {}))

        ab (for [[op :as i] instructions]
             (case op
               :is-at (let [[_ v x y] i]
                        ;; v = (x,y)
                        [{(index v) 1} [x y]])
               :is-from (let [[_ v dx dy o] i]
                          ;; v - o = (dx,dy)
                          [{(index v) 1 (index o) -1} [dx dy]])
               :between (let [[_ v a b] i]
                          ;; 2v - a - b = (0,0)
                          [{(index v) 2 (index a) -1 (index b) -1} [0 0]])))
        A (mapv first ab)
        B (mapv second ab)]
    (loop [pivot-col 0
           pivot-row 0
           A A
           B B]
      (if (or (<= (count A) pivot-row) (<= (count index) pivot-col))
        (mapv (fn [a] (/ a (get (last A) (index "X")))) (last B))

        (let [best-row (->> (range pivot-row (count A))
                            (sort-by (fn [r] (- (abs (get-in A [r pivot-col] 0)))))
                            first)]
          (if (= 0 (abs (get-in A [best-row pivot-col] 0)))
            (recur (inc pivot-col) pivot-row A B)

            (let [A (swap-at A best-row pivot-row)
                  B (swap-at B best-row pivot-row)
                  factors (->> (range (inc pivot-row) (count A))
                               (keep (fn [r]
                                       (let [
                                             factor (/ (get-in A [r pivot-col] 0)
                                                       (get-in A [pivot-row pivot-col]))]
                                         (when (not= 0 factor) [r factor]))))
                               vec)
                  B (reduce
                      (fn [B [row factor]]
                        (let [factored (mapv (fn [a b] (- a (* factor b)))
                                         (get B row)
                                         (get B pivot-row))]
                          (assoc B row factored)))
                      B
                      factors)
                  pivot-entries (filterv
                                  (fn [[col v]]
                                    (and (<= pivot-col col) (not (zero? v))))
                                  (get A pivot-row))
                  A (reduce
                      (fn [A [r factor]]
                        (if (zero? factor)
                          A
                          (update A
                                  r
                                  (fn [row]
                                    (reduce (fn [row [col v]]
                                              (let [x (- (get row col 0) (* factor v))]
                                                (if (zero? x)
                                                  (dissoc row col)
                                                  (assoc row col x))))
                                      row
                                      pivot-entries)))))
                      A
                      factors)]
              (recur (inc pivot-col) (inc pivot-row) A B))))))))
