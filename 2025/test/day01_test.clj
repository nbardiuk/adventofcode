(ns day01-test
 (:require
    [clojure.java.io :as io]
    [clojure.test :refer [deftest is testing]]
    [day01 :refer [part1 part2]]) )

(def my-input
  (delay (slurp (io/resource "input01.txt"))))


(def example1
  "L68
L30
R48
L5
R60
L55
L1
L99
R14
L82")

(deftest part1-test
  (testing "example"
    (is (= 3 (part1 example1))))
  (testing "my input"
    (is (= 1092 (part1 @my-input)))))

(deftest part2-test
  (testing "example"
    (is (= 6 (part2 example1))))
  (testing "my input"
    (is (= 6616 (part2 @my-input)))))


