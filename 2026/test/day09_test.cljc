(ns day09-test
  (:require [clojure.test :refer [deftest is]]
            [day09 :refer [part1 part2]]))

(def my-input (slurp "resources/input09.txt"))

(def example1 "...#..\n......\nF...F.\nL..7..\n......\n...#..")
(def example2
  "..........\n.|.F..|...\n..|....-..\n...L.F-..J\nL...#...-.\n.....-...|\n..7#L..|..\n|.........\n..||..-.-.\n..........")
(def example3 "F-7\n|#|\nL-J")

(deftest part1-test
  (is (= 290521 (part1 example1)))
  (is (= 1853455 (part1 example2)))
  (is (= 50104 (part1 example3)))
  (is (= 7917584989 (part1 my-input))))

#_(deftest part2-test
    (is (= 0 (part2 example)))
    (is (= 0 (part2 my-input))))

