(ns dfornika.lisp-soup.rng-test
  (:require [clojure.test :refer [deftest is testing]]
            [dfornika.lisp-soup.rng :as rng]))

(deftest same-numbers-everywhere
  ;; These exact values are checked on the JVM and under node, so a soup
  ;; replays the same in both.
  (is (= 1753845952 (rng/hash32 1)))
  (is (= 89602781 (rng/mix 1 2)))
  (is (= 850203526 (rng/mix 7 -3 1000000)))
  (testing "streams depend only on their keys"
    (let [a (rng/stream 42 1) b (rng/stream 42 1) c (rng/stream 42 2)]
      (is (= [(a) (a) (a)] [(b) (b) (b)]))
      (is (not= ((rng/stream 42 1)) (c))))))

(deftest ranges
  (let [r (rng/stream 9)]
    (dotimes [_ 500]
      (let [x (r)] (is (and (<= 0 x) (< x 1)))))
    (dotimes [_ 200]
      (let [k (rng/int-between r 2 5)] (is (<= 2 k 5))))))
