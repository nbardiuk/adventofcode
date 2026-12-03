(ns day03-test
  (:require [clojure.test :refer [deftest is]]
            [day03 :refer [part1 part2]]))

(def my-input (slurp "resources/input03.txt"))

(deftest part1-test
  (is (= 2 (part1 ".##..\n.##.#\n.....\n#.##.\n..##.")))
  (is (= 5 (part1 "#.#.#\n.....\n#.#.#\n.....\n#.#.#")))
  (is (= 427 (part1 my-input))))

(deftest part2-test
  (is (= 6 (part2 "..#....\n....#..\n.#....#\n...#...\n#....#.\n..#....\n....#..")))
  (is (= 1 (part2 ".#...\n....#\n.....\n#....\n...#.")))
  (is (= 1 (part2 "....#..\n.......\n#......\n.......\n......#\n.......\n..#....")))
  #_(is (= 2675 (part2 my-input))))
