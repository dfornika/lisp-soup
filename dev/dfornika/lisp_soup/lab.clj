(ns dfornika.lisp-soup.lab
  "Fast-forward a soup on the JVM and print how it went, to check that
  rule changes still give a lively soup before anyone watches one.

    clojure -M:lab                 3000 ticks from seed 1
    clojure -M:lab 6000 7          6000 ticks from seed 7
    clojure -M:lab 3000 7 '{:forces {:strength 2.0}}'   with rules changed"
  (:require [clojure.edn :as edn]
            [dfornika.lisp-soup.chem :as chem]
            [dfornika.lisp-soup.lang :as lang]))

(defn lineages
  "Clusters of 3 or more by lineage, and how many different programs."
  [w]
  (let [roots (filter #(neg? (aget ^ints (:parent w) %)) (range (:n w)))
        big (filter #(>= (count (chem/cluster w %)) 3) roots)
        by (frequencies (keep #(let [l (aget ^ints (:lin w) %)] (when (pos? l) l)) big))]
    {:lineages (count by)
     :top (take 4 (sort-by (comp - val) by))
     :programs (count (distinct (map #(pr-str (chem/program w %)) big)))
     :max-gen (reduce max 0 (seq (:gen w)))}))

(defn report [w]
  (let [{:keys [tick bonds clusters loose biggest formed broken energy acts reacted]} (chem/stats w)
        n (:n w)
        speed (/ (reduce + (map #(Math/hypot %1 %2) (:vx w) (:vy w))) n)]
    (println (format "tick %6d  bonds %4d  loose %4d  biggest %4d  reacted %5d  speed %.2f  energy %.2f  copies %4d  dividing %3d  tree %4d  %s"
                     tick bonds loose biggest (or reacted 0) speed energy (:copies w 0)
                     (count (chem/dividing w)) (count (:births w))
                     (pr-str (lineages w))))))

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
