(ns dfornika.lisp-soup.mutate-test
  (:require [clojure.test :refer [deftest is testing]]
            [dfornika.lisp-soup.lang :as lang]
            [dfornika.lisp-soup.mutate :as mutate]
            [dfornika.lisp-soup.rng :as rng]
            [dfornika.lisp-soup.seeds :as seeds]))

(def program (:program (first seeds/seeds)))

(deftest copying
  (testing "no mutation, no change"
    (let [still (zipmap (keys mutate/default-rates) (repeat 0))
          child (mutate/copy-program program (rng/stream 1) (assoc still :max-nodes 64))]
      (is (= program child))
      (is (= (meta program) (meta child)))))
  (testing "the same stream gives the same child"
    (is (= (mutate/copy-program program (rng/stream 5 6))
           (mutate/copy-program program (rng/stream 5 6)))))
  (testing "many generations stay runnable lists within the size limit"
    (let [rates (assoc mutate/default-rates :insert 0.2 :dup 0.2 :point 0.2 :head 0.2)
          final (reduce (fn [p i] (mutate/copy-program p (rng/stream 3 i) rates))
                        program (range 300))]
      (is (lang/form? final))
      (is (<= (lang/node-count final) 64))
      (is (map? (:fx (lang/run final {} 30))))))
  (testing "high rates change things"
    (let [rates (assoc mutate/default-rates :point 0.5 :head 0.5)]
      (is (not= program (mutate/copy-program program (rng/stream 2) rates))))))

(deftest plasmids
  (let [donor     (with-meta '(do ^{:hue 0.5 :len 30} (eat)) {:width 3})
        recipient '(do (swim 1) (eat))]
    (is (= 2 (count (mutate/plasmids donor))))
    (let [{:keys [program plasmid]} (mutate/transfer donor recipient (rng/stream 1))]
      (is (some #{plasmid} [{:width 3.0} {:hue 0.5 :len 30.0}]))
      (is (= recipient program) "the code itself doesn't change")
      (is (= 1 (count (mutate/plasmids program)))))
    (is (nil? (mutate/transfer recipient donor (rng/stream 1))))))
