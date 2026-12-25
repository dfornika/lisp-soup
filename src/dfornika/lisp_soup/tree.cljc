(ns dfornika.lisp-soup.tree
  "The family tree of the soup, from its births (see `chem/copy!`): laid
  out for drawing, and written as Newick.

  A birth is {:parent id-or-nil :tick :lin :gen :died tick-or-nil ...}.
  Founders have no parent (or one the tree has forgotten)."
  (:refer-clojure :exclude [descendants]))

(defn- kids-of
  "parent id -> child ids, each list oldest first."
  [births]
  (reduce-kv (fn [m id {:keys [parent]}]
               (if (and parent (contains? births parent))
                 (update m parent (fnil conj []) id)
                 m))
             {} births))

(defn- sorted-kids [kids births id]
  (sort-by (fn [k] [(:tick (get births k)) k]) (get kids id)))

(defn roots
  "The births with no parent in the tree, oldest first."
  [births]
  (sort-by (fn [id] [(:tick (get births id)) id])
           (filter (fn [id] (let [p (:parent (get births id))]
                              (not (and p (contains? births p)))))
                   (keys births))))

(defn descendants
  "Birth `id` and every birth below it, as a set."
  [births id]
  (let [kids (kids-of births)]
    (loop [todo [id] out #{}]
      (if-let [i (peek todo)]
        (recur (into (pop todo) (get kids i)) (conj out i))
        out))))

(defn layout
  "The tree laid out as a time chart: each birth at x = its tick and a
  row y (leaves get a row each, in order; a parent sits halfway between
  its first and last child). `alive` is the set of births with a living
  cluster. Founders that have had no copies are left out. Returns
  {:nodes {id {:x :y :parent :lin :live? :below?}} :rows n :t0 :t1};
  :below? is true when something living descends from it (itself
  included)."
  [births alive tick]
  (let [kids (kids-of births)
        ;; a founder that's had no copies is only a cluster, not a family
        births (into {} (remove (fn [[id {:keys [parent]}]]
                                  (and (not (and parent (contains? births parent)))
                                       (empty? (get kids id)))))
                     births)
        nodes (volatile! {})
        row (volatile! 0)]
    (letfn [(place [id]
              (let [{:keys [tick parent lin]} (get births id)
                    ks (sorted-kids kids births id)
                    placed (mapv place ks)
                    y (if (seq placed)
                        (/ (+ (:y (first placed)) (:y (peek placed))) 2)
                        (let [r @row] (vswap! row inc) r))
                    live? (contains? alive id)
                    node {:id id :x tick :y y :lin lin
                          :parent (when (and parent (contains? births parent)) parent)
                          :live? live?
                          :below? (or live? (boolean (some :below? placed)))}]
                (vswap! nodes assoc id node)
                node))]
      (doseq [r (roots births)] (place r)))
    {:nodes @nodes
     :rows @row
     :t0 (reduce min tick (map :tick (vals births)))
     :t1 tick}))

(defn- label [births alive id]
  (let [{:keys [lin gen]} (get births id)]
    (str "b" id "_L" lin "_g" gen (when-not (contains? alive id) "_extinct"))))

(defn newick
  "The tree in Newick, branch lengths in ticks (60 a second at 1x). Every
  node is labelled b<birth>_L<lineage>_g<generation>, with _extinct on
  the ones with no living cluster. The founders hang from one root, the
  soup, at tick 0."
  [births alive]
  (let [kids (kids-of births)]
    (letfn [(write [id parent-tick]
              (let [{:keys [tick]} (get births id)
                    ks (sorted-kids kids births id)]
                (str (when (seq ks)
                       (str "(" (apply str (interpose "," (map #(write % tick) ks))) ")"))
                     (label births alive id)
                     ":" (max 0 (- tick parent-tick)))))]
      (str "(" (apply str (interpose "," (map #(write % 0) (roots births)))) ")soup;"))))
