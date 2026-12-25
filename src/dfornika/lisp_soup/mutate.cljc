(ns dfornika.lisp-soup.mutate
  "Sloppy copying and plasmid swaps.

  `copy-program` makes a child's program: mostly the parent's, with the
  odd slip (a number nudged, an instruction swapped, a form dropped,
  doubled or invented). Metadata is copied too, and drifts.

  Plasmids: the metadata on a list (its look: length, curve, stiffness,
  hue, width) can also pass sideways from one creature to another with
  the `share` instruction, the way bacteria swap plasmids. `transfer`
  does that."
  (:require [dfornika.lisp-soup.lang :as lang]
            [dfornika.lisp-soup.rng :as rng]))

(def default-rates
  {:point     0.02    ; per atom: change a number or a sense
   :head      0.01    ; per list: swap its instruction for another
   :delete    0.01    ; per list: drop one of its forms
   :dup       0.008   ; per list: double one of its forms
   :insert    0.008   ; per list: invent a new form
   :swap      0.01    ; per list: swap two of its forms
   :jitter    0.25    ; per metadata value: nudge it
   :jitter-by 0.08    ; how far, as a share of the value's range
   :meta-add  0.01    ; per list: gain a metadata key
   :meta-drop 0.005   ; per list: lose one
   :max-nodes 64})    ; programs are trimmed back to this size

;; ---------------------------------------------------------------------
;; Inventing code

(defn random-atom [r]
  (if (rng/chance? r 0.5)
    (rng/pick r lang/senses)
    (rng/int-between r 0 9)))

(declare random-form)

(defn- random-arg [r depth kind]
  (cond
    (and (= kind :control) (< depth 2) (rng/chance? r 0.7)) (random-form r (inc depth))
    (and (< depth 2) (rng/chance? r 0.2))                    (random-form r (inc depth))
    :else                                                    (random-atom r)))

(defn random-form
  "A small new form. Instructions that act are picked more often than
  the rest, so an invented form usually does something."
  ([r] (random-form r 0))
  ([r depth]
   (let [act? (rng/chance? r 0.5)
         op   (if act?
                (rng/pick r (filter #(= :act (lang/kind-of %)) lang/op-names))
                (rng/pick r lang/op-names))
         {:keys [kind args]} (lang/ops op)
         [lo hi] args
         n    (rng/int-between r lo hi)]
     (lang/make-list (cons op (repeatedly n #(random-arg r depth kind))) nil))))

;; ---------------------------------------------------------------------
;; Metadata drift

(defn- jitter-meta [m r {:keys [jitter jitter-by meta-add meta-drop]}]
  (let [m (lang/clean-meta m)
        m (reduce-kv (fn [acc k v]
                       (if (rng/chance? r jitter)
                         (let [[lo hi] (lang/meta-keys k)
                               d (* (- (* 2 (r)) 1) jitter-by (- hi lo))]
                           (assoc acc k (+ v d)))
                         acc))
                     (or m {}) (or m {}))
        m (if (rng/chance? r meta-add)
            (let [k (rng/pick r (keys lang/meta-keys))
                  [lo hi] (lang/meta-keys k)]
              (assoc m k (rng/between r lo hi)))
            m)
        m (if (and (seq m) (rng/chance? r meta-drop))
            (dissoc m (rng/pick r (keys m)))
            m)]
    (lang/clean-meta m)))

;; ---------------------------------------------------------------------
;; Copying

(defn- mutate-atom [x r rates]
  (if (rng/chance? r (:point rates))
    (if (and (number? x) (rng/chance? r 0.7))
      (lang/clamp (+ x (if (rng/chance? r 0.5) 1 -1)) -9 9)
      (random-atom r))
    x))

(defn- remove-at [v i] (into (subvec v 0 i) (subvec v (inc i))))
(defn- insert-at [v i x] (into (conj (subvec v 0 i) x) (subvec v i)))

(defn- mutate-list [form r rates]
  (let [m     (jitter-meta (meta form) r rates)
        items (vec form)
        ;; the instruction
        items (if (and (seq items) (rng/chance? r (:head rates)))
                (let [old  (first items)
                      kind (lang/kind-of old)
                      same (filter #(= kind (lang/kind-of %)) lang/op-names)]
                  (assoc items 0 (if (and kind (rng/chance? r 0.7))
                                   (rng/pick r same)
                                   (rng/pick r lang/op-names))))
                items)
        n     (count items)
        ;; forms after the instruction: drop, double, invent, swap
        items (if (and (> n 2) (rng/chance? r (:delete rates)))
                (remove-at items (rng/int-between r 1 (dec n)))
                items)
        n     (count items)
        items (if (and (> n 1) (rng/chance? r (:dup rates)))
                (let [i (rng/int-between r 1 (dec n))]
                  (insert-at items i (nth items i)))
                items)
        n     (count items)
        items (if (rng/chance? r (:insert rates))
                (insert-at items (rng/int-between r (min 1 n) n) (random-form r 1))
                items)
        n     (count items)
        items (if (and (> n 2) (rng/chance? r (:swap rates)))
                (let [i (rng/int-between r 1 (dec n))
                      j (rng/int-between r 1 (dec n))]
                  (assoc items i (nth items j) j (nth items i)))
                items)
        items (mapv (fn [x] (if (lang/form? x)
                              (mutate-list x r rates)
                              (mutate-atom x r rates)))
                    items)]
    (lang/make-list items m)))

(defn- trim
  "Drop forms from the end of the longest lists until the program fits."
  [form max-nodes]
  (loop [form form]
    (if (<= (lang/node-count form) max-nodes)
      form
      (let [paths (->> (lang/list-paths form)
                       (filter #(> (count (lang/get-at form %)) 1)))
            big   (apply max-key #(lang/node-count (lang/get-at form %)) paths)
            smaller (lang/update-at form big
                                    (fn [l] (lang/make-list (butlast l) (meta l))))]
        (if (= smaller form) form (recur smaller))))))

(defn copy-program
  "The child's program: a sloppy copy of `program`. `r` is an
  `rng/stream`, so the result depends only on the stream's keys."
  ([program r] (copy-program program r default-rates))
  ([program r rates]
   (let [rates (merge default-rates rates)
         child (mutate-list program r rates)]
     (if (and (lang/form? child) (seq child))
       (trim child (:max-nodes rates))
       program))))

;; ---------------------------------------------------------------------
;; Plasmids

(defn plasmids
  "Every [path metadata] in the program."
  [program]
  (keep (fn [p] (when-let [m (lang/clean-meta (meta (lang/get-at program p)))]
                  [p m]))
        (lang/list-paths program)))

(defn transfer
  "Pass one of `donor`'s plasmids to `recipient`: copy a random part's
  metadata onto a random part of the recipient, over whatever was there
  for the same keys. Returns {:program new-recipient :plasmid m}, or nil
  when the donor has none."
  [donor recipient r]
  (when-let [ps (seq (plasmids donor))]
    (let [[_ m] (rng/pick r ps)
          path  (rng/pick r (lang/list-paths recipient))]
      {:plasmid m
       :program (lang/update-at recipient path
                                (fn [l] (lang/make-list l (lang/clean-meta (merge (meta l) m)))))})))
