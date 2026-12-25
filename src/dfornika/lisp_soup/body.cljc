(ns dfornika.lisp-soup.body
  "How a program becomes a body.

  Every list in the program is one segment: an elongated, rounded bar.
  A list's child lists hang off its far end, joined by a small bolt, so
  the body has the same shape as the code tree. The root points backward
  from the creature's heading, so the body trails behind it as it swims.

  Every body has a head at the front, where the root list starts. A list
  with no lists inside it is a limb's end: it grows a little tail, unless
  it reads the light, in which case it ends in another head (an eye on a
  stalk). Metadata `:head` overrides that either way (0.5 or more: a
  head; less: a tail), and like the rest of the metadata it drifts and
  spreads as a plasmid, so heads can come and go down a line.

  A list's metadata sets its segment's look (:len, :curve, :stiff, :hue,
  :width, :head). Whatever the metadata leaves out comes from a hash of the code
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
                       :phase  (* tau (r))
                       ;; drawn after the rest, so adding them left the
                       ;; numbers above as they were
                       :tail-len (+ 0.45 (* 0.5 (r)))
                       :eyes     (if (< (r) 0.3) 1 2)})))

(defn end-tangent
  "The direction a segment ends in, relative to its start, for a
  quadratic curve from (0,0) to (len,0) through (len/2, curve*len/2)."
  [curve]
  (Math/atan2 (- curve) 1.0))

;; ---------------------------------------------------------------------
;; Pieces: a segment split into short bends, so it can flex in the middle

(defn piece-count
  "How many pieces a segment of length `len` is drawn as."
  [len]
  (max 1 (min 4 (long (Math/round (/ len 13.0))))))

(defn- quad-at
  "Point `t` along the quadratic from (0,0) through (qx,qy) to (ex,ey)."
  [qx qy ex ey t]
  (let [u (- 1 t)]
    [(+ (* 2 u t qx) (* t t ex))
     (+ (* 2 u t qy) (* t t ey))]))

(defn pieces
  "A segment's curve (from (0,0) through (len/2, curve*len/2) to (len,0))
  cut into `n` pieces of equal parameter length. Each piece is in its own
  frame: it runs from (0,0) to (:len 0) through control point (:qx :qy),
  and :rot turns it from the frame before (the segment's own frame for
  the first piece). Pieces join end to start. :end-rot turns the last
  piece's frame back to the direction the segment ends in, for the
  limbs that hang off it."
  [len curve n]
  (let [px (/ len 2) py (/ (* curve len) 2)
        ;; the quadratic's blossom: endpoints and control of any sub-curve
        blossom (fn [a b]
                  [(+ (* (+ (* (- 1 a) b) (* a (- 1 b))) px) (* a b len))
                   (* (+ (* (- 1 a) b) (* a (- 1 b))) py)])
        ps (loop [k 0 prev-a 0.0 acc []]
             (if (= k n)
               acc
               (let [a  (/ k (double n))
                     b  (/ (inc k) (double n))
                     [sx sy] (blossom a a)
                     [ex ey] (blossom b b)
                     [cx cy] (blossom a b)
                     phi (Math/atan2 (- ey sy) (- ex sx))
                     co  (Math/cos (- phi)) si (Math/sin (- phi))
                     dx  (- cx sx) dy (- cy sy)]
                 (recur (inc k) phi
                        (conj acc {:len (Math/hypot (- ex sx) (- ey sy))
                                   :qx  (- (* co dx) (* si dy))
                                   :qy  (+ (* si dx) (* co dy))
                                   :rot (- phi prev-a)
                                   :t0  a :t1 b})))))
        total (reduce + (map :rot ps))]
    {:pieces ps
     :end-rot (- (end-tangent curve) total)}))

(defn piece-point
  "Where point `t` (0-1 along the whole segment) falls: [piece-index x y],
  with (x, y) in that piece's frame."
  [ps t]
  (let [n (count ps)
        k (min (dec n) (long (Math/floor (* t n))))
        {:keys [len qx qy]} (nth ps k)
        [x y] (quad-at qx qy len 0.0 (- (* t n) k))]
    [k x y]))

(defn- reads-light? [form]
  (some #(= 'light %) form))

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

(defn layout
  "The body for `program`, with `base-hue` (0-1) as the creature's own
  colour. Returns

    {:segments [...] :radius r :cx cx :cy cy :stiff avg :length total}

  Each segment has its look (:len :curve :stiff :hue :width :phase),
  :parent (index, nil for the root), :path (into the program), :depth,
  :joint (its angle relative to where its parent ends), :marks (the kind
  of each atom in the list, drawn as dots along it), :op (the kind of
  its instruction), :pieces and :end-rot (see `pieces`), :head (:start
  for the root's head, :end for a head at a limb's end, else nil),
  :tail (the tail's length, for limb ends without a head; else nil),
  :eyes, and where it lies at rest
  (:x :y start, :a direction, :ex :ey end), in body coordinates with the
  creature's heading along +x. (:cx, :cy) is the body's middle; :radius
  reaches its farthest end from there (tails not counted). :heads and
  :tails count them."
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
                    end-a (+ a (end-tangent curve))
                    leaf? (empty? kids)
                    head  (:head p)
                    head  (cond
                            (nil? parent) :start
                            (some? head)  (when (>= head 0.5) :end)
                            (and leaf? (reads-light? form)) :end)
                    tail  (when (and leaf? (not= head :end))
                            (* (:tail-len p) (max 10.0 len)))
                    {ps :pieces end-rot :end-rot} (pieces len curve (piece-count len))]
                (vswap! out conj
                        (merge (dissoc p :spread :jitter :tail-len)
                               {:parent parent :path path :depth depth :joint joint
                                :op    (mark-kind (first form))
                                :marks (mapv mark-kind (remove lang/form? (rest form)))
                                :head  head
                                :tail  tail
                                :pieces ps :end-rot end-rot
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
       :heads    (count (filter :head segs))
       :tails    (count (filter :tail segs))
       :length   (reduce + (map :len segs))})))
