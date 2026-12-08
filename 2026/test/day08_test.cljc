(ns day08-test
  (:require [clojure.test :refer [deftest is]]
            [day08 :refer [part1 part2]]))

(def my-input (slurp "resources/input08.txt"))

(def example "Seed: abcde\nPassword start: 60\nPassword length: 8")

(deftest part1-test
  (is (= "dceacbed" (part1 example)))
  (is (= "vtrkcgftvskcvtrk" (part1 my-input))))

(deftest part2-test
  (is (= "edebcaac" (part2 example)))
  (is (= "trcksvgfttvcksvg" (part2 my-input))))

