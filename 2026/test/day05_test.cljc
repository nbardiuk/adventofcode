(ns day05-test
  (:require [clojure.test :refer [deftest is]]
            [day05 :refer [part1 part2]]))

(def my-input (slurp "resources/input05.txt"))

(def example "[9] [*9] [/2] [1->9] [oct] [bksp]")

(deftest part1-test
  (is (= 4268 (part1 example)))
  (is (= 18798 (part1 my-input))))

(deftest part2-test
  (is (= 35332647 (part2 example)))
  (is (= 41088027 (part2 my-input))))
