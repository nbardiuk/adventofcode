(ns day02-test
  (:require [clojure.test :refer [deftest is]]
            [day02 :refer [part1 part2]]))


(def my-input (slurp "resources/input02.txt"))

(deftest part1-test
  (is (= 16 (part1 "obbvb")))
  (is (= 11 (part1 "roygbv")))
  (is (= 30 (part1 "vbgyor")))
  (is (= 35 (part1 "vvvvvv")))
  (is (= 3672 (part1 my-input))))

(deftest part2-test
  (is (= 32 (part2 "rybryb")))
  (is (= 33 (part2 "vrvbvg")))
  (is (= 55 (part2 "groovyyoyo")))
  (is (= 103 (part2 "roygbvroygbvroygbv")))
  (is (= 5959 (part2 my-input))))
