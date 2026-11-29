(ns day03
  (:require [clojure.string :as str]))


(defn parse-input
  [s]
  (for [line (str/split-lines s)] (mapv parse-long (re-seq #"\d" line))))

(defn index-of [y xs] (first (keep-indexed (fn [i x] (when (= y x) i)) xs)))

(defn part1
  [input]
  (reduce +
    (for [jolts (parse-input input)]
      (first (for [n (range 9 0 -1)
                   :let [i (index-of n jolts)]
                   :when (and i (< i (dec (count jolts))))
                   :let [m (apply max (subvec jolts (inc i)))]]
               (+ (* 10 n) m))))))



(defn chop
  [k xs idx]
  (if (= k (count idx))
    (mapv #(nth xs %) (sort idx))
    (let [mini (apply min (conj idx (count xs)))
          maxi (apply max (conj idx -1))
          ; [o] (reduce (fn [[mxi mx] [i x]] (if (< mx x) [i x] [mxi mx]))
          ;       [-1 -1]
          ;       (keep-indexed (fn [i x]
          ;                       (when (and (< maxi i) (not (idx i))) [i
          ;                       x]))
          ;                     xs))
          [i] (reduce (fn [[mxi mx] [i x]] (if (<= mx x) [i x] [mxi mx]))
                [-1 -1]
                (keep-indexed (fn [i x]
                                (when (and (< mini i) (not (idx i))) [i x]))
                              xs))
          [r] (reduce (fn [[mxi mx] [i x]] (if (< mx x) [i x] [mxi mx]))
                [-1 -1]
                (keep-indexed (fn [i x]
                                (when (and (< i mini) (not (idx i))) [i x]))
                              xs))]
      (chop k
            xs
            (conj idx
                  (cond ;;(<= 0 o) o
                    (<= 0 i) i
                    :else r))))))


(defn part2
  [input]
  (reduce +
    (for [jolts (parse-input input)]
      (->> (chop 12 jolts #{})
           (reduce (fn [acc i] (+ (* 10 acc) i)) 0)))))
