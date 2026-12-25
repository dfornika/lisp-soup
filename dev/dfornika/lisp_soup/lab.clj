(ns dfornika.lisp-soup.lab
  "Fast-forward a soup on the JVM and print how it went, to check that
  rule changes still give a lively soup before anyone watches one.

    clojure -M:lab                 3000 ticks from seed 1
    clojure -M:lab 6000 7          6000 ticks from seed 7
    clojure -M:lab 3000 7 '{:forces {:strength 2.0}}'   with rules changed"
  (:require [clojure.edn :as edn]
            [dfornika.lisp-soup.chem :as chem]
            [dfornika.lisp-soup.lang :as lang]))

(defn report [w]
  (let [{:keys [tick bonds clusters loose biggest formed broken energy acts reacted]} (chem/stats w)
        n (:n w)
        speed (/ (reduce + (map #(Math/hypot %1 %2) (:vx w) (:vy w))) n)]
    (println (format "tick %6d  bonds %4d  clusters %4d  loose %4d  biggest %4d  formed %5d  broken %5d  reacted %5d  speed %.2f  energy %.2f"
                     tick bonds clusters loose biggest formed broken (or reacted 0) speed energy))))

(defn -main [& [ticks seed overrides]]
  (let [ticks (Long/parseLong (or ticks "3000"))
        seed  (Long/parseLong (or seed "1"))
        ov    (edn/read-string (or overrides "{}"))
        every (max 1 (quot ticks 20))]
    (loop [w (chem/create seed 1.6 ov) t 0]
      (when (zero? (mod t every)) (report w))
      (if (< t ticks)
        (recur (chem/step w) (inc t))
        (let [roots (filter #(neg? (aget ^ints (:parent w) %)) (range (:n w)))
              big   (apply max-key #(count (chem/cluster w %)) roots)]
          (println "\nThe biggest cluster reads:")
          (println (lang/program->str (chem/program w big) 60)))))))
