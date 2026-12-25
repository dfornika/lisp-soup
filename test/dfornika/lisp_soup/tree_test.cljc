(ns dfornika.lisp-soup.tree-test
  (:require [clojure.test :refer [deftest is testing]]
            [dfornika.lisp-soup.tree :as tree]))

(def births
  {0 {:parent nil :tick 0 :lin 1 :gen 0}
   1 {:parent 0 :tick 100 :lin 1 :gen 1}
   2 {:parent 0 :tick 250 :lin 1 :gen 1 :died 900}
   3 {:parent 1 :tick 400 :lin 1 :gen 2}
   ;; a founder that never copied
   4 {:parent nil :tick 0 :lin 2 :gen 0}})

(deftest layout
  (let [{:keys [nodes rows t0 t1]} (tree/layout births #{0 1 3} 1000)]
    (testing "founders with no copies are left out; every other birth gets a node"
      (is (= #{0 1 2 3} (set (keys nodes)))))
    (testing "leaves get a row each; a parent sits between its children"
      (is (= 2 rows))
      (is (= #{0 1} (set (map (comp :y nodes) [2 3]))))
      (is (= 0.5 (double (:y (nodes 0))))))
    (testing "and whether something living descends from it"
      (is (:below? (nodes 0)))
      (is (not (:below? (nodes 2)))))
    (is (= [0 1000] [t0 t1]))))

(deftest newick
  (is (= "((b3_L1_g2:300)b1_L1_g1:100,b2_L1_g1_extinct:250)b0_L1_g0:0,b4_L2_g0_extinct:0)soup;"
         (subs (tree/newick births #{0 1 3}) 1)))
  (is (= #{1 3} (tree/descendants births 1))))
