(ns dfornika.lisp-soup.lang-test
  (:require [clojure.test :refer [deftest is testing]]
            [dfornika.lisp-soup.lang :as lang]))

(def sense {:light 6 :energy 10 :near 2 :flow 1 :age 3 :rnd 5})

(deftest running
  (testing "actions add up as effects"
    (let [{:keys [fx used]} (lang/run '(do (swim 3) (eat) (eat) (turn (- rnd 7))) sense 50)]
      (is (== 3 (:thrust fx)))
      (is (= 2 (:eat fx)))
      (is (== -2 (:turn fx)))
      (is (= 6 used))))
  (testing "if, when, rep and comparisons"
    (is (= 1 (:copy (:fx (lang/run '(if (> light 4) (copy) (eat)) sense 50)))))
    (is (= 0 (:copy (:fx (lang/run '(when (< energy 5) (copy)) sense 50)))))
    (is (= 4 (:copy (:fx (lang/run '(rep 9 (copy)) sense 50))))))
  (testing "the budget cuts long programs short"
    (let [{:keys [fx used]} (lang/run '(do (eat) (eat) (eat) (eat) (eat)) sense 3)]
      (is (= 3 used))
      (is (= 2 (:eat fx)))))
  (testing "nonsense gives 0 instead of failing"
    (is (map? (:fx (lang/run '(swim) sense 10))))
    (is (map? (:fx (lang/run '(blorp (eat) 3) sense 10))))
    (is (= 1 (:eat (:fx (lang/run '(blorp (eat) 3) sense 10)))))
    (is (map? (:fx (lang/run '((eat) (5 swim)) sense 10))))
    (is (map? (:fx (lang/run '() sense 10))))))

(deftest trees
  (let [p (with-meta '(do (eat) (when (> energy 3) ^{:hue 0.2} (copy))) {:len 20})]
    (is (= 12 (lang/node-count p)))
    (is (= 5 (lang/list-count p)))
    (is (= [[] [1] [2] [2 1] [2 2]] (vec (lang/list-paths p))))
    (is (= '(copy) (lang/get-at p [2 2])))
    (testing "update-at keeps metadata"
      (let [q (lang/update-at p [2 2] (fn [_] '(eat)))]
        (is (= {:len 20} (meta q)))
        (is (= '(eat) (lang/get-at q [2 2])))))
    (testing "the structural hash ignores metadata"
      (is (= (lang/shash p) (lang/shash (with-meta p {:hue 0.9}))))
      (is (not= (lang/shash p) (lang/shash '(do (eat))))))))

(deftest printing
  (is (= "^{:len 20} (do (eat))" (lang/program->str (with-meta '(do (eat)) {:len 20}))))
  (is (= "(do\n  (swim 3)\n  (when (> energy 12) (copy) (copy)))"
         (lang/program->str '(do (swim 3) (when (> energy 12) (copy) (copy))) 40)))
  (is (= {:hue 0.25} (lang/clean-meta {:hue 1.25 :line 3}))))
