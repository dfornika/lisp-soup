(ns dfornika.lisp-soup.lab
  "Fast-forward a soup on the JVM and print how it went, to check that
  rule changes still give a lively soup before anyone watches one.

    clojure -M:lab            30000 ticks from seed 1
    clojure -M:lab 60000 7    60000 ticks from seed 7

  `top` is the share of the soup held by its most common seed line, so
  it shows whether one line is taking over."
  (:require [dfornika.lisp-soup.lang :as lang]
            [dfornika.lisp-soup.world :as world]))

(defn report [w]
  (let [{:keys [tick population births deaths shares bites buds immigrants generation
                lineages mean-nodes names]} (world/stats w)
        top (if (pos? population) (/ (reduce max 0 (vals names)) (double population)) 0.0)]
    (println (format "tick %6d  pop %3d  births %5d  buds %4d  deaths %5d  bites %5d  shares %4d  immigrants %3d  max gen %3d  lineages %2d  top %3.0f%%  mean size %.1f  %s"
                     tick population births buds deaths bites shares immigrants generation
                     lineages (* 100 top) mean-nodes (into (sorted-map) names)))))

(defn -main [& [ticks seed]]
  (let [ticks (Long/parseLong (or ticks "30000"))
        seed  (Long/parseLong (or seed "1"))
        every (max 1 (quot ticks 10))]
    (loop [w (world/create seed 1.6) t 0]
      (when (zero? (mod t every)) (report w))
      (if (< t ticks)
        (recur (world/step w) (inc t))
        (let [oldest (apply max-key :generation (:creatures w))]
          (println "\nMost evolved creature, generation" (:generation oldest) "of the" (:name oldest) "line:")
          (println (lang/program->str (:program oldest) 60)))))))
