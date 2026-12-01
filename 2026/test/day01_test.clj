(ns day01-test
  (:require [clojure.test :refer [deftest is testing]]
            [day01 :refer [part1 part2]]))

(def example1 "57\n57\n55\n57\n76\n78\n57\n45\n43\n78\n43\n76\n43\n78\n57\n45\n57\n76\n43\n43\n76")

(def my-input (slurp "resources/input01.txt"))

(deftest part1-test
  (testing "example" (is (= 186276 (part1 example1))))
  (testing "my input" (is (= 33712536 (part1 my-input)))))

(deftest part2-test
  (testing "example" (is (= 193050 (part2 example1))))
  (testing "my input" (is (= 39373224 (part2 my-input)))))
