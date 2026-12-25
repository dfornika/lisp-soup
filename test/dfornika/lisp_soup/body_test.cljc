(ns dfornika.lisp-soup.body-test
  (:require [clojure.test :refer [deftest is testing]]
            [dfornika.lisp-soup.body :as body]
            [dfornika.lisp-soup.lang :as lang]
            [dfornika.lisp-soup.seeds :as seeds]))

(deftest one-segment-per-list
  (doseq [{:keys [program hue]} seeds/seeds]
    (let [b (body/layout program hue)]
      (is (= (lang/list-count program) (count (:segments b))))
      (is (pos? (:radius b)))
      (is (every? #(< -1e6 (:ex %) 1e6) (:segments b))))))

(deftest metadata-sets-the-look
  (let [b (body/layout (with-meta '(do (eat)) {:len 33 :hue 0.4 :curve 0.5}) 0.9)
        root (first (:segments b))]
    (is (== 33 (:len root)))
    (is (< (Math/abs (- 0.4 (:hue root))) 1e-9))
    (is (== 0.5 (:curve root))))
  (testing "children hang off their parent's end"
    (let [{:keys [segments]} (body/layout '(do (eat) (swim 1)) 0.5)
          [root a b] segments]
      (is (= 0 (:parent a) (:parent b)))
      (is (== (:ex root) (:x a)))
      (is (== (:ey root) (:y b)))))
  (testing "the same code always looks the same"
    (is (= (body/layout '(do (eat) (copy)) 0.3) (body/layout '(do (eat) (copy)) 0.3)))))
