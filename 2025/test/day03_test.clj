(ns day03-test
 (:require
    [clojure.java.io :as io]
    [clojure.test :refer [deftest is testing]]
    [day03 :refer [part1 part2]]) )

(def my-input
  (delay (slurp (io/resource "input03.txt"))))


(def example1
  "987654321111111
811111111111119
234234234234278
818181911112111")

(deftest part1-test
  (testing "example"
    (is (= 357 (part1 example1))))
  (testing "my input"
    (is (= 17435 (part1 @my-input)))))

(deftest part2-test
  (testing "example"
    (is (= 3121910778619 (part2 example1))))
  (testing "my input"
    (is (= 0 (part2 @my-input)))))
;; 171486022344739 is too low


