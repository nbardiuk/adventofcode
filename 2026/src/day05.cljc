(ns day05
  (:require
    [clojure.set :as set]
    [clojure.string :as str]))

(defn parse-button [s]
  (let [[a b c] (re-seq #"\d|[*/\->]+|oct|bksp" s)]
    (cond
      (= "oct" a) [:oct]
      (= "bksp" a) [:bksp]
      (= "*" a) [:* (parse-long b)]
      (= "/" a) [:quot (parse-long b)]
      (= "->" b) [:-> (parse-long a) (parse-long c)]
      :else [:conj (parse-long a)])))

(defn parse-buttons [input]
  (->> (re-seq #"\[[^\]]+\]" input)
       (mapv parse-button)))

(defn display-limit [state new-state]
  (if (< 9999 new-state)
    state
    new-state))

(defn apply-button
  [state [op a b]]
  (display-limit
    state
    (case op
      :oct (parse-long (format "{:o}" state))
      :bksp (quot state 10)
      :* (* state a)
      :quot (quot state a)
      :-> (parse-long (str/replace (str state) (str a) (str b)))
      :conj (+ (* 10 state) a))))

(defn part1 [input]
  (let [buttons (parse-buttons input)]
    (->> (for [a buttons
               b buttons
               c buttons]
           (-> 0
               (apply-button a)
               (apply-button b)
               (apply-button c)))
         distinct
         (reduce + 0))))

(defn part2 [input]
  (let [buttons (parse-buttons input)]
    (loop [seen #{}
           queue #{0}]
      (if (empty? queue)
        (reduce + 0 seen)
        (let [state (first queue)
              queue (disj queue state)
              new-states (->> buttons
                              (mapv #(apply-button state %))
                              (remove seen)
                              (into #{}))]
          (recur (set/union seen new-states)
                 (set/union queue new-states)))))))


