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

(deftest heads-and-tails
  (doseq [{:keys [program hue]} seeds/seeds]
    (let [{:keys [segments heads tails]} (body/layout program hue)
          leaves (remove (fn [s] (some #(= (:path s) (pop (:path %)))
                                       (filter :parent segments)))
                         segments)]
      (testing "the root always has the head at the front"
        (is (= :start (:head (first segments))))
        (is (= 1 (count (filter #(= :start (:head %)) segments)))))
      (testing "every limb's end has a tail or a head"
        (is (every? #(or (:tail %) (= :end (:head %)) (nil? (:parent %))) leaves)))
      (is (= heads (count (filter :head segments))))
      (is (= tails (count (filter :tail segments))))))
  (testing "a list that reads the light ends in a head"
    (let [{:keys [segments]} (body/layout '(do (if (< light 4) (swim 4) (eat))) 0.1)
          eye (some #(when (= [1 1] (:path %)) %) segments)]
      (is (= :end (:head eye)))
      (is (nil? (:tail eye)))))
  (testing ":head metadata grows or removes a head"
    (let [{:keys [segments]} (body/layout (list 'do (with-meta '(eat) {:head 0.9})
                                                (with-meta '(< light 4) {:head 0.1}))
                                          0.1)
          [_ a b] segments]
      (is (= :end (:head a)))
      (is (nil? (:tail a)))
      (is (nil? (:head b)))
      (is (some? (:tail b))))))

(defn- close? [a b] (< (Math/abs (- a b)) 1e-9))

(deftest pieces-rebuild-the-curve
  (doseq [len [6.0 13.0 27.0 60.0] curve [-1.0 -0.3 0.0 0.7]
          n [1 2 3 4]]
    (let [{:keys [pieces end-rot]} (body/pieces len curve n)
          ;; walk the chain of frames to the last piece's end
          [x y a] (reduce (fn [[x y a] {:keys [rot] plen :len}]
                            (let [a (+ a rot)]
                              [(+ x (* plen (Math/cos a))) (+ y (* plen (Math/sin a))) a]))
                          [0.0 0.0 0.0] pieces)]
      (is (= n (count pieces)))
      (is (close? len x))
      (is (close? 0.0 y))
      (is (close? (body/end-tangent curve) (+ a end-rot)))))
  (testing "a point along the segment lands in the right piece"
    (let [{:keys [pieces]} (body/pieces 30.0 0.0 3)]
      (is (= 0 (first (body/piece-point pieces 0.1))))
      (is (= 2 (first (body/piece-point pieces 0.9))))
      (is (close? 5.0 (second (body/piece-point pieces 0.5)))))))
