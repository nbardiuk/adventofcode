(ns day07-test
  (:require [clojure.test :refer [deftest is]]
            [day07 :refer [part1 part2]]))

(def my-input (slurp "resources/input07.txt"))

(def example1
  "A is at 10606,13707\nB is +17,-161 from A\nC is -91,+60 from D\nE is at 10379,13888\nG is +0,-0 from H\nSHOVEL is between F and C\nF is at 9960,13817\nD is between E and B")

(def example2
  "A is at 12,20\nX is between A and B\nB is +4,-6 from X")

(deftest part1-test
  (is (= [10185 13797] (part1 example1)))
  (is (= [10599 11485] (part1 my-input))))

(deftest part2-test
  (is (= [16 14] (part2 example2)))
  (is (= [14464 16258] (part2 my-input))))

