(ns day02-test
 (:require
    [clojure.java.io :as io]
    [clojure.test :refer [deftest is testing]]
    [day02 :refer [part1 part2]]) )

(def my-input
  (delay (slurp (io/resource "input02.txt"))))


(def example1
  "11-22,95-115,998-1012,1188511880-1188511890,222220-222224,1698522-1698528,446443-446449,38593856-38593862,565653-565659,824824821-824824827,2121212118-2121212124")

(deftest part1-test
  (testing "example"
    (is (= 1227775554 (part1 example1))))
  (testing "my input"
    (is (= 52316131093 (part1 @my-input)))))

(deftest part2-test
  (testing "example"
    (is (= 4174379265 (part2 example1))))
  (testing "my input"
    (is (= 69564213293 (part2 @my-input)))))


