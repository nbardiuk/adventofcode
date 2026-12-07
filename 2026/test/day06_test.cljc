(ns day06-test
  (:require [clojure.test :refer [deftest is]]
            [day06 :refer [part1 part2]]))

(def my-input (slurp "resources/input06.txt"))

(def example "7-8\n6-9,8\n1-4,6\n5-7,6,2\n9-2,4\n3-1\n8-3")

(deftest part1-test
  (is (= 6 (part1 example)))
  (is (= 1360 (part1 my-input))))

(deftest part2-test
  (is (= [12 22] (part2 example {1 [11 20] 2 [10 22] 3 [12 20]} 7)))
  (is (= [46 37] (part2 my-input {1 [47 30] 2 [29 59] 3 [56 35]} 2026))))
