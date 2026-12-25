(ns dfornika.lisp-soup.chem-test
  (:require [clojure.test :refer [deftest is testing]]
            [dfornika.lisp-soup.chem :as chem]
            [dfornika.lisp-soup.seeds :as seeds]))

(deftest programs-round-trip
  (testing "a seed program broken into particles reads back the same"
    (doseq [{:keys [program]} seeds/seeds]
      (let [parts (chem/decompose program)
            children (reduce (fn [ch [i [_ p]]] (if p (update ch p conj i) ch))
                             (vec (repeat (count parts) []))
                             (map-indexed vector parts))
            w {:forms (mapv first parts) :children children}]
        (is (= program (chem/program w 0)))
        (is (= (meta program) (meta (chem/program w 0))))))))

(defn- consistent? [{:keys [n parent children kind]}]
  (and (every? (fn [i] (every? #(= i (aget parent %)) (nth children i))) (range n))
       (every? (fn [j] (let [p (aget parent j)]
                         (or (neg? p) (some #{j} (nth children p)))))
               (range n))
       (every? (fn [i] (<= (count (nth children i)) (chem/valence (aget kind i)))) (range n))))

(deftest a-soup-of-particles
  (let [w0 (chem/create 3 1.5 {:world {:particles 300 :area 250000}})
        w  (chem/run w0 600)
        s  (chem/stats w)]
    (is (= 300 (:n w) (:particles s)))
    (is (= 600 (:tick w)))
    (is (pos? (:formed s)) "bonds form")
    (is (pos? (:broken s)) "and break")
    (is (true? (boolean (consistent? w0))))
    (is (true? (boolean (consistent? w))))
    (testing "no loops: every particle reaches a root"
      (is (every? #(neg? (aget (:parent w) (chem/root-of w %))) (range (:n w)))))
    (testing "everything stays in the world"
      (is (every? #(< -1e-9 (aget (:x w) %) (:w w)) (range (:n w))))
      (is (every? #(< -1e-9 (aget (:y w) %) (:h w)) (range (:n w)))))
    (testing "the same seed gives the same soup"
      (let [w2 (chem/run (chem/create 3 1.5 {:world {:particles 300 :area 250000}}) 600)]
        (is (= (vec (:x w)) (vec (:x w2))))
        (is (= (vec (:parent w)) (vec (:parent w2))))))
    (testing "every cluster reads as a program"
      (let [i (first (filter #(seq (nth (:children w) %)) (range (:n w))))
            root (chem/root-of w i)]
        (is (seq? (chem/program w root)))
        (is (= (count (chem/cluster w root))
               (count (filter seq? (tree-seq seq? seq (chem/program w root))))))))))

(deftest changing-rules-live
  (let [w (chem/create 1 1.0 {:world {:particles 50 :area 60000}})
        w (chem/step w)]
    (is (= 2.0 (get-in (chem/set-rule w [:forces :strength] 2.0) [:rules :forces :strength])))
    (let [w2 (chem/set-rule w [:water :current] 0.0)]
      (is (every? zero? (map :amp (get-in w2 [:fluid :modes])))))
    (let [t (chem/random-table (constantly 0.75))
          w3 (chem/set-rule w [:table] t)]
      (is (nil? (:matrix w3)))
      (is (= t (get-in w3 [:rules :table]))))))

(defn- lone
  "A soup of a few particles with these forms, bonded parent-first as
  given ([form parent-index]), placed in a row, with no water, no pull
  and no jostling, so only the code moves them."
  [parts]
  (let [n (count parts)
        w (chem/create 1 1.0 {:world {:particles n :area 400000 :clustered 0.0}
                              :forces {:strength 0.0 :heat 0.0}
                              :bonds {:decay 0.0 :fuse 9.0}
                              :water {:current 0.0}})
        parent (int-array (map #(or (second %) -1) parts))]
    (assoc w
           :forms (mapv first parts)
           :kind (int-array (map #(chem/kind-of (first %)) parts))
           :parent parent
           :children (reduce (fn [ch [i [_ p]]] (if p (update ch p conj i) ch))
                             (vec (repeat n [])) (map-indexed vector parts))
           :x (double-array (map #(+ 300.0 (* 11 %)) (range n)))
           :y (double-array n 300.0))))

(deftest code-runs
  (testing "a swimming chain moves toward its head"
    (let [w  (lone [['(do) nil] ['(swim 9) 0] ['(swim 9) 1]])
          w2 (chem/run w 60)
          cx (fn [w] (/ (reduce + (:x w)) 3))]
      ;; the head (particle 0) is at the small-x end of the row
      (is (< (cx w2) (- (cx w) 5)))
      (is (< (aget (:energy w2) 1) 3.0) "swimming costs energy")
      (is (pos? (get-in w2 [:acts "swim"])))))
  (testing "eating in the light gains energy"
    (let [w  (lone [['(eat) nil]])
          w2 (chem/run w 100)]
      (is (> (aget (:energy w2) 0) 3.0))))
  (testing "glow shines"
    (let [w2 (chem/step (lone [['(glow 9) nil]]))]
      (is (> (aget (:glow w2) 0) 0.5)))))
