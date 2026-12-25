(ns dfornika.lisp-soup.body
  "How a program becomes a body.

  Every list in the program is one segment: an elongated, rounded bar.
  A list's child lists hang off its far end, joined by a small bolt, so
  the body has the same shape as the code tree. The root points backward
  from the creature's heading, so the body trails behind it as it swims.

  A list's metadata sets its segment's look (:len, :curve, :stiff, :hue,
  :width). Whatever the metadata leaves out comes from a hash of the code
  inside the list, so it's loose and a little surprising: the same code
  always looks the same, a small change to the code can bend or recolour
  a limb, and a change elsewhere can leave it alone.

  The result is plain data, so the renderer only draws it, and tests can
  check it on the JVM."
  (:require [dfornika.lisp-soup.lang :as lang]
            [dfornika.lisp-soup.rng :as rng]))

(def ^:private tau (* 2 Math/PI))

(defn- props
  "A list's look: its metadata, with the gaps filled from its hash."
  [form depth base-hue]
  (let [r     (rng/stream (lang/shash form) depth)
        atoms (count (remove lang/form? (rest form)))
        dflt  {:len   (+ 10 (* 5 atoms) (* 14 (r)))
               :curve (* 0.7 (- (* 2 (r)) 1))
               :stiff (+ 0.2 (* 0.6 (r)))
               :hue   (mod (+ base-hue (* 0.16 (- (r) 0.5))) 1.0)
               :width (* (+ 4.5 (* 3.5 (r))) (max 0.45 (- 1 (* 0.14 depth))))}
        given (lang/clean-meta (meta form))]
    (merge dflt given {:spread (+ 0.5 (* 0.7 (r)))
                       :jitter (* 0.35 (- (r) 0.5))
                       :phase  (* tau (r))})))

(defn- mark-kind [x]
  (cond
    (number? x) :num
    (symbol? x) (or (lang/kind-of x) :sym)
    :else       :sym))

(defn- child-angles
  "Angles for `n` limbs fanned out from a segment's end."
  [n spread]
  (if (<= n 1)
    [0.0]
    (let [total (min 2.6 (* spread (dec n)))]
      (mapv #(+ (- (/ total 2)) (* % (/ total (dec n)))) (range n)))))

(defn end-tangent
  "The direction a segment ends in, relative to its start, for a
  quadratic curve from (0,0) to (len,0) through (len/2, curve*len/2)."
  [curve]
  (Math/atan2 (- curve) 1.0))

(defn layout
  "The body for `program`, with `base-hue` (0-1) as the creature's own
  colour. Returns

    {:segments [...] :radius r :cx cx :cy cy :stiff avg :length total}

  Each segment has its look (:len :curve :stiff :hue :width :phase),
  :parent (index, nil for the root), :path (into the program), :depth,
  :joint (its angle relative to where its parent ends), :marks (the kind
  of each atom in the list, drawn as dots along it), :head (the kind of
  its instruction, which colours its bolt), and where it lies at rest
  (:x :y start, :a direction, :ex :ey end), in body coordinates with the
  creature's heading along +x. (:cx, :cy) is the body's middle; :radius
  reaches its farthest end from there."
  [program base-hue]
  (let [out (volatile! [])]
    (letfn [(walk [form path depth parent joint x y a]
              (let [p   (props form depth base-hue)
                    {:keys [len curve]} p
                    idx (count @out)
                    ex  (+ x (* len (Math/cos a)))
                    ey  (+ y (* len (Math/sin a)))
                    kids (keep-indexed (fn [i c] (when (lang/form? c) [(inc i) c])) (rest form))
                    angles (child-angles (count kids) (:spread p))
                    end-a (+ a (end-tangent curve))]
                (vswap! out conj
                        (merge (dissoc p :spread :jitter)
                               {:parent parent :path path :depth depth :joint joint
                                :head  (mark-kind (first form))
                                :marks (mapv mark-kind (remove lang/form? (rest form)))
                                :x x :y y :a a :ex ex :ey ey}))
                (doseq [[[i c] ang] (map vector kids angles)]
                  (let [cp (props c (inc depth) base-hue)
                        j  (+ ang (:jitter cp))]
                    (walk c (conj path i) (inc depth) idx j ex ey (+ end-a j))))))]
      (walk program [] 0 nil Math/PI 0.0 0.0 Math/PI))
    (let [segs @out
          n    (count segs)
          ;; the middle: the average of the segment midpoints
          cx   (/ (reduce + (map #(/ (+ (:x %) (:ex %)) 2) segs)) n)
          cy   (/ (reduce + (map #(/ (+ (:y %) (:ey %)) 2) segs)) n)
          far  (reduce max 0
                       (map (fn [s]
                              (+ (/ (:width s) 2)
                                 (max (Math/hypot (- (:ex s) cx) (- (:ey s) cy))
                                      (Math/hypot (- (:x s) cx) (- (:y s) cy)))))
                            segs))]
      {:segments segs
       :cx       cx
       :cy       cy
       :radius   far
       :stiff    (/ (reduce + (map :stiff segs)) n)
       :length   (reduce + (map :len segs))})))
