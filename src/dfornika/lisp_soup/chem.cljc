(ns dfornika.lisp-soup.chem
  "Chemistry: the soup as particles of code.

  Every particle carries one small form, like `(swim 2)`, `(eat)` or
  `(when)`: a list with its own atoms but no lists inside. Its kind is
  its head symbol (maths and senses count as one kind, `math`). Kinds
  pull and push each other through a table, particle-life style, the way
  colours do in async-life: closer than :r-min everything pushes apart,
  and from there out to :r-max each pair pulls or pushes by the table.
  The table needn't be symmetric, so things chase.

  Particles that are drawn to each other bolt together when they touch,
  if the one taking the other has a free slot (its valence: `do` holds
  up to four, `if` and `when` three, `rep` and maths two, actions one). A bond is a spring;
  pulled too far, it snaps. Bonds nest: a particle's bonded children are
  the lists inside its list, so every cluster reads as a program tree.
  Nothing runs the code yet. That's the next layer.

  Particles ride the water, so the current and its swirls carry them
  and tear clusters apart, and they push back on it a little.

  The particle count is fixed. State lives in arrays for speed, and
  `step` copies them first, so it's a pure function of the world."
  (:require [dfornika.lisp-soup.fluid :as fluid]
            [dfornika.lisp-soup.lang :as lang]
            [dfornika.lisp-soup.rng :as rng]
            [dfornika.lisp-soup.seeds :as seeds]))

(def ^:private tau (* 2 Math/PI))

;; ---------------------------------------------------------------------
;; Kinds

(def kinds
  "Every kind, by its head symbol. Maths and senses share `math`."
  '[do if when rep swim turn eat copy glow stir share bite bud math])

(def ^:private kind-index (zipmap kinds (range)))

(defn kind-of
  "A form's kind, as its index in `kinds`."
  [form]
  (let [h (first form)]
    (or (and (symbol? h) (kind-index (symbol (name h))))
        (kind-index 'math))))

(defn valence
  "How many particles one of kind `k` can hold as its children."
  [k]
  (let [s (nth kinds k)]
    (cond (= 'do s) 4
          ('#{if when} s) 3
          (= 'rep s) 2
          (= 'math s) 2
          :else 1)))

(def kind-hues
  "A colour (hue, 0-1) per kind, spread round the wheel so neighbours in
  the list differ."
  (mapv #(mod (* % 0.381966) 1.0) (range (count kinds))))

;; ---------------------------------------------------------------------
;; The table

(defn random-table
  "A table of how much each kind is drawn to each other kind, -1 to 1,
  from rng stream `r`, as EDN: {kind {kind number}}."
  [r]
  (into (sorted-map-by #(compare (str %1) (str %2)))
        (for [a kinds]
          [a (into (sorted-map-by #(compare (str %1) (str %2)))
                   (for [b kinds]
                     [b (/ (Math/round (double (* 100 (- (* 2 (r)) 1)))) 100.0)]))])))

(defn matrix
  "The table as a flat array, row-major (row is drawn to column). Missing
  entries are 0; values are kept in -1..1."
  [table]
  (let [n (count kinds)
        a (double-array (* n n))]
    (dotimes [i n]
      (dotimes [j n]
        (let [v (get-in table [(nth kinds i) (nth kinds j)] 0)]
          (aset a (+ j (* n i)) (if (number? v) (max -1.0 (min 1.0 (double v))) 0.0)))))
    a))

;; ---------------------------------------------------------------------
;; Rules

(def default-rules
  {:world  {:area       800000   ; world units², shaped to the screen
            :particles  1200     ; how many, always
            :clustered  0.35}    ; share that start bonded in seed programs
   :forces {:strength   1.0      ; slider: scales the whole table
            :force      0.06     ; push or pull at the table's 1.0
            :r-min      9        ; closer than this, everything pushes apart
            :r-max      55       ; slider: beyond this, nothing
            :friction   0.88     ; velocity kept per tick
            :heat       0.04     ; random jostling each tick
            :max-speed  3.0}
   :bonds  {:touch      10       ; how close two particles must be to bond
            :fuse       0.25     ; how strongly drawn they must be
            :length     11       ; a bond's rest length
            :spring     0.06     ; how hard it pulls back to that
            :snap       2.2      ; slider: stretched past this many lengths, it snaps
            :decay      0.0006}  ; chance a bond lets go by itself each tick
   :water  {:current    1.0      ; slider: scales the background current
            :carry      1.0      ; how much particles ride the water
            :push-back  0.0      ; how much they push it (off for now: costly)
            :cell       40
            :modes      3
            :strength   0.45
            :pull       0.01
            :viscosity  0.15
            :damping    0.995
            :iterations 8}})

(defn merge-rules [overrides]
  (merge-with (fn [a b] (if (and (map? a) (map? b)) (merge a b) b))
              default-rules overrides))

;; ---------------------------------------------------------------------
;; Breaking programs into particles

(defn- own-form
  "A list without the lists inside it: the head and its atoms."
  [l]
  (lang/make-list (remove lang/form? l) (meta l)))

(defn decompose
  "A program as particles: [[form parent-index] ...], root first, each
  child after its parent and siblings in order."
  [program]
  (let [out (volatile! [])]
    (letfn [(walk [l parent]
              (let [i (count @out)]
                (vswap! out conj [(own-form l) parent])
                (doseq [c (rest l) :when (and (lang/form? c) (seq c))]
                  (walk c i))))]
      (walk program nil))
    @out))

(def ^:private form-pool
  "Every list in the seed programs, as a single-particle form."
  (vec (mapcat (fn [{:keys [program]}] (map first (decompose program))) seeds/seeds)))

;; ---------------------------------------------------------------------
;; Making a soup

(defn- wrap [x size] (let [m (mod x size)] (if (neg? m) (+ m size) m)))

(defn create
  "A new chemistry soup from `seed`, shaped like a screen `aspect`
  (width/height) wide, with `overrides` merged into the rules. Starts
  with some seed programs whole, as bonded clusters, and the rest of the
  particles loose."
  ([seed aspect] (create seed aspect {}))
  ([seed aspect overrides]
   (let [rs (merge-rules overrides)
         {:keys [area particles clustered]} (:world rs)
         {:keys [cell modes strength]} (:water rs)
         aspect (max 0.4 (min 2.5 aspect))
         w0 (Math/sqrt (* area aspect))
         nx (max 8 (long (Math/round (/ w0 cell))))
         ny (max 8 (long (Math/round (/ (/ w0 aspect) cell))))
         W  (double (* nx cell)) H (double (* ny cell))
         r  (rng/stream seed 101)
         n  particles
         ;; clusters: whole seed programs, laid out as little trees
         placed (loop [acc [] k 0]
                  (if (>= (count acc) (* clustered n))
                    acc
                    (let [{:keys [program]} (rng/pick r seeds/seeds)
                          parts (decompose program)
                          base  (count acc)
                          cx (* W (r)) cy (* H (r)) a0 (* tau (r))
                          laid  (reduce (fn [laid [form parent]]
                                          (let [[px py] (if parent
                                                          (let [{:keys [x y]} (nth laid parent)] [x y])
                                                          [cx cy])
                                                a (+ a0 (* 2.4 (count laid)))
                                                d (if parent 11.0 0.0)]
                                            (conj laid {:form form
                                                        :parent (when parent (+ base parent))
                                                        :x (+ px (* d (Math/cos a)))
                                                        :y (+ py (* d (Math/sin a)))})))
                                        [] parts)]
                      (if (> (+ (count acc) (count laid)) n)
                        acc
                        (recur (into acc laid) (inc k))))))
         loose  (for [_ (range (- n (count placed)))]
                  {:form (rng/pick r form-pool) :parent nil
                   :x (* W (r)) :y (* H (r))})
         all    (vec (concat placed loose))
         xs (double-array (map #(wrap (:x %) W) all))
         ys (double-array (map #(wrap (:y %) H) all))
         parent (int-array (map #(or (:parent %) -1) all))
         children (reduce (fn [ch i] (let [p (aget parent i)]
                                       (if (neg? p) ch (update ch p conj i))))
                          (vec (repeat n [])) (range n))
         table (random-table (rng/stream seed 102))
         base  (fluid/background-modes (rng/stream seed 103) modes strength)
         fluid (fluid/make nx ny cell base)]
     {:seed seed :tick 0 :rules (assoc rs :table table)
      :w W :h H :n n
      :x xs :y ys
      :vx (double-array n) :vy (double-array n)
      :forms (mapv :form all)
      :kind (int-array (map #(kind-of (:form %)) all))
      :parent parent
      :children children
      :fluid (assoc-in fluid [:modes] (mapv #(update % :amp * (get-in rs [:water :current])) base))
      :base-modes base
      :formed 0 :broken 0})))

;; ---------------------------------------------------------------------
;; Trees

(defn root-of
  "The root of the cluster particle `i` is in."
  [{:keys [^ints parent]} i]
  (loop [i i k 0]
    (let [p (aget parent i)]
      (if (or (neg? p) (> k 10000)) i (recur p (inc k))))))

(defn cluster
  "Every particle in the cluster under `root`, root first."
  [{:keys [children]} root]
  (loop [todo [root] out []]
    (if-let [i (first todo)]
      (recur (into (vec (rest todo)) (nth children i)) (conj out i))
      out)))

(defn program
  "The cluster under `root` read as a program: each particle's form, with
  its children's programs after its own atoms."
  [{:keys [forms children] :as world} root]
  (let [form (nth forms root)]
    (lang/make-list (concat form (map #(program world %) (nth children root)))
                    (meta form))))

;; ---------------------------------------------------------------------
;; One tick

(defn- kernel
  "Particle-life force at distance r for attraction a: a push closer
  than r-min, then a tent of height a out to r-max."
  [r a r-min r-max]
  (if (< r r-min)
    (- (/ r r-min) 1.0)
    (* a (- 1.0 (/ (Math/abs (double (- (* 2 r) r-max r-min))) (- r-max r-min))))))

(defn step
  "The soup one tick later."
  [{:keys [n ^ints kind children fluid tick] :as world}]
  (let [rules (:rules world)
        {:keys [strength force friction max-speed]} (:forces rules)
        {:keys [touch fuse length spring snap decay]} (:bonds rules)
        heat  (double (get-in rules [:forces :heat] 0.0))
        r     (rng/stream (:seed world) 104 tick)
        {:keys [carry push-back]} (:water rules)
        n     (long n)
        w     (double (:w world)) h (double (:h world))
        r-min (double (get-in rules [:forces :r-min]))
        r-max (max (+ r-min 1.0) (double (get-in rules [:forces :r-max])))
        span  (- r-max r-min)
        touch2 (* (double touch) (double touch))
        fuse  (double fuse)
        ^doubles m (or (:matrix world) (matrix (:table rules)))
        nk    (long (count kinds))
        ^doubles x0 (:x world) ^doubles y0 (:y world)
        ^doubles vx (aclone ^doubles (:vx world))
        ^doubles vy (aclone ^doubles (:vy world))
        ^ints parent (aclone ^ints (:parent world))
        hw (/ w 2) hh (/ h 2)
        ;; a grid of r-max cells, as linked lists through `nxt`
        gx (max 1 (long (Math/floor (/ w r-max))))
        gy (max 1 (long (Math/floor (/ h r-max))))
        ^ints heads (int-array (* gx gy) -1)
        ^ints nxt   (int-array n -1)
        ^ints cells (int-array n)
        _ (dotimes [i n]
            (let [c (+ (min (dec gx) (long (Math/floor (* gx (/ (aget x0 i) w)))))
                       (* gx (min (dec gy) (long (Math/floor (* gy (/ (aget y0 i) h)))))))]
              (aset cells i (int c))
              (aset nxt i (aget heads c))
              (aset heads c (int i))))
        f     (* (double force) (double strength))
        rmax2 (* r-max r-max)
        ;; children counts, so bonding can check for a free slot
        ^ints nkids (int-array (map count children))
        offers (volatile! [])]
    ;; 1. pull and push between neighbours
    (dotimes [i n]
      (let [xi (aget x0 i) yi (aget y0 i) ki (long (aget kind i))
            row (* nk ki)
            c  (long (aget cells i))
            ci (rem c gx) cj (quot c gx)
            pi (long (aget parent i))
            room? (< (aget nkids i) (valence ki))]
        (dotimes [dj 3]
          (let [cy (let [v (+ cj dj -1)] (if (< v 0) (+ v gy) (if (>= v gy) (- v gy) v)))
                ;; a world only one or two cells high sees a row twice
                skip-row? (and (< gy 3) (pos? dj)
                               (== cy (let [v (dec cj)] (if (< v 0) (+ v gy) v))))]
            (when-not skip-row?
              (dotimes [di 3]
                (let [cx (let [v (+ ci di -1)] (if (< v 0) (+ v gx) (if (>= v gx) (- v gx) v)))
                      skip? (and (< gx 3) (pos? di)
                                 (== cx (let [v (dec ci)] (if (< v 0) (+ v gx) v))))]
                  (when-not skip?
                    (loop [j (long (aget heads (+ cx (* gx cy))))]
                      (when (>= j 0)
                        (when-not (or (== i j) (== pi j) (== (aget parent j) i))
                          (let [dx (- (aget x0 j) xi)
                                dx (if (> dx hw) (- dx w) (if (< dx (- hw)) (+ dx w) dx))
                                dy (- (aget y0 j) yi)
                                dy (if (> dy hh) (- dy h) (if (< dy (- hh)) (+ dy h) dy))
                                r2 (+ (* dx dx) (* dy dy))]
                            (when (and (< r2 rmax2) (> r2 1e-9))
                              (let [r (Math/sqrt r2)
                                    a (aget m (+ (aget kind j) row))
                                    kern (if (< r r-min)
                                           (- (/ r r-min) 1.0)
                                           (* a (- 1.0 (/ (Math/abs (- (* 2.0 r) r-max r-min)) span))))
                                    k (/ (* f kern) r)]
                                (aset vx i (+ (aget vx i) (* k dx)))
                                (aset vy i (+ (aget vy i) (* k dy)))
                                ;; touching, drawn together, and I have room:
                                ;; offer to take j as my child
                                (when (and room? (< r2 touch2) (> a fuse)
                                           (neg? (aget parent j)))
                                  (vswap! offers conj [i j]))))))
                        (recur (long (aget nxt j)))))))))))))
    ;; 2. bonds: springs, and bonds that are new or that snap
    (let [children (volatile! children)
          formed (volatile! 0)
          broken (volatile! 0)]
      ;; new bonds, in order; skip any that would close a loop
      (doseq [[i j] @offers]
        (when (and (neg? (aget parent j))
                   (< (count (nth @children i)) (valence (aget kind i)))
                   (not= j (root-of {:parent parent} i)))
          (aset parent (int j) (int i))
          (vswap! children update i conj j)
          (vswap! formed inc)))
      ;; springs
      (dotimes [j n]
        (let [i (aget parent j)]
          (when (>= i 0)
            (let [dx (- (aget x0 j) (aget x0 i))
                  dx (cond (> dx hw) (- dx w) (< dx (- hw)) (+ dx w) :else dx)
                  dy (- (aget y0 j) (aget y0 i))
                  dy (cond (> dy hh) (- dy h) (< dy (- hh)) (+ dy h) :else dy)
                  d  (max 1e-6 (Math/sqrt (+ (* dx dx) (* dy dy))))]
              (if (or (> d (* snap length)) (< (r) decay))
                (do (aset parent j -1)
                    (vswap! children update i (fn [cs] (filterv #(not= j %) cs)))
                    (vswap! broken inc))
                (let [k (* spring (- d length) (/ 1.0 d))]
                  (aset vx j (- (aget vx j) (* k dx)))
                  (aset vy j (- (aget vy j) (* k dy)))
                  (aset vx i (+ (aget vx i) (* k dx)))
                  (aset vy i (+ (aget vy i) (* k dy)))))))))
      ;; 3. move: friction, a speed limit, and the water carries them
      (let [^doubles xs (double-array n)
            ^doubles ys (double-array n)
            pushes (volatile! [])]
        (dotimes [i n]
          (let [ux (+ (* friction (aget vx i)) (* heat (- (r) 0.5)))
                uy (+ (* friction (aget vy i)) (* heat (- (r) 0.5)))
                sp (Math/sqrt (+ (* ux ux) (* uy uy)))
                s  (if (> sp max-speed) (/ max-speed sp) 1.0)
                ux (* s ux) uy (* s uy)
                [fu fv] (fluid/sample fluid (aget x0 i) (aget y0 i))]
            (aset vx i ux)
            (aset vy i uy)
            (aset xs i (double (wrap (+ (aget x0 i) ux (* carry fu)) w)))
            (aset ys i (double (wrap (+ (aget y0 i) uy (* carry fv)) h)))
            (when (pos? (double push-back))
              (vswap! pushes conj [(aget x0 i) (aget y0 i) (* push-back ux) (* push-back uy)]))))
        (assoc world
               :tick (inc tick)
               :x xs :y ys :vx vx :vy vy
               :parent parent
               :children @children
               :matrix m
               :formed (+ (:formed world) @formed)
               :broken (+ (:broken world) @broken)
               :fluid (fluid/step fluid tick @pushes [] (:water rules)))))))

(defn run [world k] (reduce (fn [w _] (step w)) world (range k)))

;; ---------------------------------------------------------------------
;; Changing the rules while it runs

(defn set-rule
  "The soup with the rule at `path` (e.g. [:forces :strength]) set to
  `v`. A new table drops the cached matrix; a new current strength
  rescales the water's background waves."
  [world path v]
  (let [world (assoc-in world (into [:rules] path) v)]
    (cond
      (= path [:table]) (dissoc world :matrix)
      (= path [:water :current])
      (let [base (or (:base-modes world) (get-in world [:fluid :modes]))]
        (-> world
            (assoc :base-modes base)
            (assoc-in [:fluid :modes] (mapv #(update % :amp * v) base))))
      :else world)))

;; ---------------------------------------------------------------------
;; Looking at it

(defn pick
  "The particle nearest (x, y), if one is within `slop`."
  [{:keys [n w h ^doubles x ^doubles y]} px py slop]
  (loop [i 0 best nil bd slop]
    (if (< i n)
      (let [dx (let [d (- (aget x i) px)] (- d (* w (Math/round (/ d w)))))
            dy (let [d (- (aget y i) py)] (- d (* h (Math/round (/ d h)))))
            d  (Math/sqrt (+ (* dx dx) (* dy dy)))]
        (if (< d bd) (recur (inc i) i d) (recur (inc i) best bd)))
      best)))

(defn stats [{:keys [n ^ints parent tick formed broken] :as world}]
  (let [roots (filter #(neg? (aget parent %)) (range n))
        sizes (frequencies (map #(count (cluster world %)) roots))
        bonded (count (filter #(>= (aget parent %) 0) (range n)))]
    {:tick tick
     :particles n
     :bonds bonded
     :clusters (count roots)
     :loose (get sizes 1 0)
     :biggest (reduce max 0 (keys sizes))
     :formed formed
     :broken broken}))
