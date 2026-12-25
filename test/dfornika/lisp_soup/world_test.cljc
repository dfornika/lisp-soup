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

(defn- two-creatures
  "An empty soup with two creatures of different lines side by side."
  [prog-a prog-b energy-a]
  (let [w (world/create 1 1.0 {:world {:population 0 :min-pop 0}})
        mk (fn [id prog x energy]
             (assoc (world/new-creature {:program prog :hue 0.5 :x x :y 300.0
                                         :heading 0.0 :energy energy :name (str id)})
                    :id id :lineage id :born 0 :max-age 100000))]
    (assoc w :creatures [(mk 1 prog-a 300.0 energy-a) (mk 2 prog-b 320.0 20.0)]
             :next-id 3)))

(deftest biting
  (let [w  (two-creatures '(do (bite)) '(do (eat) (glow 1)) 10.0)
        w1 (world/step w)
        [a b] (:creatures w1)]
    (is (= 1 (:bites w1)))
    (is (= 1 (:bites a)))
    (is (> (:energy a) 10.0) "the biter gains")
    (is (< (:energy b) 19.0) "the bitten loses")
    (testing "kin don't bite kin"
      (let [w (update w :creatures (fn [cs] (mapv #(assoc % :lineage 1) cs)))]
        (is (zero? (:bites (world/step w))))))))

(deftest budding
  (let [prog '(do (glow 1) (do (eat) (bud)))
        w  (two-creatures prog '(do (eat)) 30.0)
        w1 (world/step w)
        bud (some #(when (= 1 (:parent %)) %) (:creatures w1))]
    (is (= 1 (:buds w1)))
    (is (= 3 (count (:creatures w1))))
    (is (some? bud))
    (testing "the bud is the root with the limb that holds the bud"
      (is (= 'do (first (:program bud))))
      (is (= 2 (count (:program bud)))))
    (is (< (:energy (first (:creatures w1))) 30.0))))
