(ns dfornika.lisp-soup.world-test
  (:require [clojure.test :refer [deftest is testing]]
            [dfornika.lisp-soup.lang :as lang]
            [dfornika.lisp-soup.world :as world]))

(defn- summary [w]
  (mapv (juxt :id :program :generation #(Math/round (* 1000 (double (:x %)))))
        (:creatures w)))

(deftest a-soup-runs
  (let [w0 (world/create 7 1.5)
        w  (world/run w0 1500)]
    (is (= 1500 (:tick w)))
    (is (pos? (count (:creatures w))))
    (is (<= (count (:creatures w)) (get-in w [:rules :world :max-pop])))
    (is (every? #(and (<= 0 (:x %) (:w w)) (<= 0 (:y %) (:h w))) (:creatures w)))
    (is (every? :id (:creatures w)))
    (is (= (count (:creatures w)) (count (distinct (map :id (:creatures w))))))
    (testing "the same seed gives the same soup"
      (is (= (summary w) (summary (world/run (world/create 7 1.5) 1500)))))
    (testing "and another seed another"
      (is (not= (summary w) (summary (world/run (world/create 8 1.5) 1500)))))))

(deftest births-and-copies
  (let [w (world/run (world/create 3 1.0) 4000)]
    (is (pos? (:births w)))
    (is (some #(pos? (:generation %)) (:creatures w)))
    (is (every? #(lang/form? (:program %)) (:creatures w)))))

(deftest picking
  (let [w (world/create 1 1.0)
        c (first (:creatures w))]
    (is (= (:id c) (:id (world/pick w (:x c) (:y c) 5))))))
