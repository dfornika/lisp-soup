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

(defn colonies
  "Colonies (clusters holding two or more cells of 2+ on links), the
  biggest by cells, hunters (clusters of 3+ with a bite in them) and
  others of 3+."
  [w]
  (let [n (:n w) ^ints parent (:parent w) ^ints kind (:kind w)
        lk (.indexOf ^java.util.List chem/kinds 'link)
        bk (.indexOf ^java.util.List chem/kinds 'bite)
        roots (chem/cluster-roots n parent)
        cells (chem/cell-roots n parent kind)
        csize (frequencies (seq cells))
        by-cluster (group-by #(aget roots %) (range n))
        big (filter (fn [[_ ms]] (>= (count ms) 3)) by-cluster)
        ncells (fn [ms] (count (filter #(and (= % (aget cells %)) (>= (csize % 0) 2)) ms)))
        cols (keep (fn [[_ ms]] (let [k (ncells ms)] (when (>= k 2) k))) big)
        hunters (count (filter (fn [[_ ms]] (some #(= bk (aget kind %)) ms)) big))]
    {:colonies (count cols) :most-cells (reduce max 0 cols)
     :hunters hunters :others (- (count big) hunters)}))

(defn report [w]
  (let [{:keys [tick bonds clusters loose biggest formed broken energy acts reacted]} (chem/stats w)
        n (:n w)
        speed (/ (reduce + (map #(Math/hypot %1 %2) (:vx w) (:vy w))) n)]
    (println (format "tick %6d  bonds %4d  loose %4d  biggest %4d  reacted %5d  speed %.2f  energy %.2f  copies %4d  dividing %3d  tree %4d  %s"
                     tick bonds loose biggest (or reacted 0) speed energy (:copies w 0)
                     (count (chem/dividing w)) (count (:births w))
                     (pr-str (lineages w))))
    (println (format "             bitten %5d  grafted %4d  cut %4d  blocked %5d  stung %5d  %s"
                     (:bitten w 0) (:grafted w 0) (:cut w 0) (:blocked w 0) (:stung w 0) (pr-str (colonies w))))
    (when-let [[_ nh np f t sh v] (peek (:race w))]
      (println (format "             race: %3d hunters fang %.2f tough %.2f | %3d prey shell %.2f venom %.2f"
                       nh f t np sh v)))))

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
