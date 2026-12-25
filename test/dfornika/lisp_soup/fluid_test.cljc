(ns dfornika.lisp-soup.fluid-test
  (:require [clojure.test :refer [deftest is]]
            [dfornika.lisp-soup.fluid :as fluid]
            [dfornika.lisp-soup.rng :as rng]))

(defn- finite? [x] (and (number? x) (< (Math/abs (double x)) 1e6)))

(deftest water-moves-and-stays-sane
  (let [f0 (fluid/make 16 12 40 (fluid/background-modes (rng/stream 1) 3 0.45))
        f  (reduce (fn [f t] (fluid/step f t [[100 100 2 0] [-5 900 0 -2]] [[320 240 1]] {}))
                   f0 (range 200))]
    (is (every? finite? (concat (seq (:u f)) (seq (:v f)))))
    (is (pos? (fluid/speed-at f 100 100)))
    (is (= (fluid/sample f 10 10) (fluid/sample f (+ 10 640) (- 10 480))) "it wraps")
    (is (zero? (fluid/speed-at f0 50 50)) "step doesn't change the flow it's given")))
