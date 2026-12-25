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

  Every cluster runs its program, a few steps a tick, and each action
  happens at the particle that holds it: `swim` pushes that particle
  toward the cluster's head and sets it waving side to side, `turn` leans
  it sideways, `eat` turns the light where it sits into energy, `glow`
  makes it shine, `stir` swirls the water there. Swimming costs energy,
  and energy seeps along bonds, so a cluster swims on what its eaters
  catch. The water drags harder across a bond than along it, so a waving
  chain glides along its length like an eel. `copy` builds a copy of
  the cluster from loose parts nearby (see `copy!`). `bite` takes a piece
  of a neighbour of another lineage (see `bite!`). A `link` holds whole
  cells on long soft tethers, as a colony. (`bud` and `share` do nothing
  yet.)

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
  '[do if when rep swim turn eat copy glow stir share bite bud math link])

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
          ('#{if when link} s) 3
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

(def ^:private math-heads '[+ - < > min max])

(defn random-reactions
  "A list of reactions from rng stream `r`, as EDN. Each says: when a
  particle of kind :when (first) touches one of kind :when (second), with
  one of kind :near close by if :near isn't nil, they react. They turn
  into the kinds in :makes, let go of every bond they hold if :snap is
  true, and release :burst of energy: a shove outward on everything
  nearby, a ripple in the water, heat, and sparks."
  [r]
  (vec (for [_ (range 22)]
         (let [a (rng/pick r kinds)
               b (rng/pick r kinds)
               change (fn [k] (if (< (r) 0.55) (rng/pick r kinds) k))]
           {:when  [a b]
            :near  (when (< (r) 0.3) (rng/pick r kinds))
            :makes [(change a) (change b)]
            :burst (/ (Math/round (double (* 10 (+ 0.4 (* 1.8 (r)))))) 10.0)
            :snap  (< (r) 0.5)}))))

(defn- reaction-index
  "For every pair of kinds, the first reaction they take part in (its
  position in `reactions`), or -1: a flat array, row-major."
  [reactions]
  (let [nk (count kinds)
        a  (int-array (* nk nk) -1)]
    (doseq [[ri {[x y] :when}] (map-indexed vector (reverse reactions))]
      (let [i (kind-index x) j (kind-index y)]
        (when (and i j)
          (aset a (+ j (* nk i)) (int (- (count reactions) 1 ri))))))
    a))

(defn- retype
  "`form` with its head changed to kind `k`'s symbol (a random maths
  symbol for `math`)."
  [form k r]
  (let [s (nth kinds k)
        head (if (= 'math s) (rng/pick r math-heads) s)]
    (lang/make-list (cons head (rest form)) (meta form))))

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
   :links  {:length     50       ; a link's tethers: rest length (they only pull, never push),
            :spring     0.3      ;   how hard they pull back (times a bond's),
            :snap       2.4      ;   stretched past this many lengths, they snap,
            :decay      0.25}    ;   and how often they let go by themselves (times a bond's)
   :bonds  {:touch      10       ; how close two particles must be to bond
            :fuse       0.25     ; how strongly drawn they must be
            :length     11       ; a bond's rest length
            :spring     0.06     ; how hard the stiffest bond pulls back to that
            :give       0.6      ; slider: springiness, 0 stiff to 1 soft, for every bond
            :damp       0.08     ; how much a bond calms stretching and squashing
            :bend       0.03     ; slider: how hard bonds keep to their angles
            :kin        0.1      ; how much the table still pulls within a cluster
            :snap       2.2      ; slider: stretched past this many lengths, it snaps
            :decay      0.0006}  ; chance a bond lets go by itself each tick
   :code   {:budget     12       ; steps a cluster runs each tick
            :thrust     0.012    ; push per unit of swim
            :wave       0.03     ; side-to-side wave per unit of swim
            :wave-speed 0.25     ; how fast the wave runs (radians a tick)
            :lean       0.006    ; sideways push per unit of turn
            :swim-cost  0.0015   ; energy per unit of swim
            :eat        0.03     ; energy per eat in full light
            :cap        10.0     ; most energy a particle holds
            :start      3.0      ; energy each particle starts with
            :seep       0.05     ; share of the difference that flows along a bond each tick
            :stir       0.01     ; how hard stir swirls the water
            :across     0.12     ; extra drag across a bond, on top of friction
            ;; copying: a cluster that runs `copy` builds a duplicate of
            ;; itself, part by part, from loose particles near it
            :max-copy   24       ; clusters with a cell bigger than this don't copy
            :max-colony 72       ; nor clusters bigger than this, all their cells together
            :copy-cost  0.25     ; energy each part costs
            :grab       160      ; how far it reaches for a part
            :tug        0.3      ; how hard it draws the part in
            :patience   120      ; ticks it waits for a part before going on without it
            :lifetime   3000     ; ticks a copy can take before it's given up
            :slip       0.06     ; chance a part of the wrong kind goes in
            :drop       0.04     ; chance a part (and what hangs off it) is left out
            :extra      0.05     ; chance an extra part goes in
            :drift      0.1      ; how far numbers and :stiff drift when copied
            :steal      true     ; a copier may take a part off the end of another cluster
            ;; dividing: a copy grows beside its parent, held there by a
            ;; soft tie, and the two are pushed apart when it's done
            :apart      11       ; how far apart their middles sit, per √size of each
            :tie        0.004    ; how hard the tie holds them there
            :split      0.6      ; how hard they're pushed apart at the end
            :link-cost  1.0      ; energy a daughter staying tethered costs (for its link)
            ;; biting: `bite` takes one piece of a neighbour of another lineage
            :bite-rate  0.3      ; chance a bite that runs is tried, each tick
            :bite-reach 16       ; how close the prey must be
            :bite-cost  0.15     ; energy each try costs
            :bite-size  3        ; a branch this small (or a whole cluster) goes in one bite; else just a tip
            :bite-gain  1.5      ; energy the biter gets per particle digested
            :graft      0.15     ; chance an intact branch is grafted on whole, not digested
            :digest-heat 2.0     ; heat a digested particle gets (it can't bond till it cools)
            ;; the arms race: traits every particle carries (see `trait-keys`)
            :trait-step 0.2      ; how far a trait can drift when copied
            :trait-seed 0.8      ; the most of each trait a seed cluster can start with
            :upkeep     0.00015  ; energy per particle per tick, per unit of all traits
            :shell-slow 0.6      ; how much a full shell slows swimming
            :bite-edge  2.0      ; how much fang beyond shell raises a bite's chance (from 50%)
            :sting      2.0      ; energy a biter loses per particle of full venom it eats
            ;; the family tree: births kept for drawing it
            :fade       2400     ; ticks an extinct branch stays in the tree
            :tree-max   1200}    ; most births kept
   :react  {:rate       0.35     ; slider: chance a touching reacting pair reacts, per tick
            :unstable   1.0      ; slider: how much bigger clusters strain and crack
            :strain     30       ; a cluster this size feels the strain double
            :push       1.5      ; outward shove per unit of burst
            :reach      34       ; how far a burst reaches
            :ripple     0.5      ; how hard it shoves the water
            :heat       0.5      ; heat per unit of burst, near it
            :cool       0.95     ; heat kept per tick
            :jostle     0.5      ; jostling per unit of heat
            :hot-rate   2.0      ; reactions this much likelier per unit of heat
            :melt       1.5      ; how much heat weakens a particle's pull (and it can't bond when hot)
            :tail       3.0      ; how wide reaction energies spread: lower, wider (a power law)
            :crackers   0.001    ; chance a reaction is a real cracker
            :cracker    10.0     ; how much bigger a cracker is
            :crack      4.0}     ; a burst this big snaps the bonds close to it
   :light  {:patches    4        ; soft bright patches that drift about
            :base       0.05}    ; light everywhere else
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
  (into (vec (mapcat (fn [{:keys [program]}] (map first (decompose program))) seeds/seeds))
        ;; and a few links, so colonies can come together by chance
        (repeat 2 '(link))))

;; ---------------------------------------------------------------------
;; Making a soup

(defn- wrap [x size] (let [m (mod x size)] (if (neg? m) (+ m size) m)))

(defn- kind-stiffness
  "How stiff a bond to a particle of kind `k` usually is: blocks of code
  hold like rods, single actions dangle on tethers."
  [k]
  (let [s (nth kinds k)]
    (cond (= 'do s) 0.8
          ('#{if when} s) 0.6
          (= 'link s) 0.5
          (= 'rep s) 0.5
          (= 'math s) 0.45
          :else 0.3)))

(defn stiffness
  "How stiff the bond from this particle's form to its parent is, 0 to 1,
  from its `:stiff` metadata (or its kind, if it has none)."
  [form]
  (let [v (:stiff (meta form))]
    (if (number? v) (max 0.0 (min 1.0 (double v))) (kind-stiffness (kind-of form)))))

(defn bend
  "The angle, in radians, that this particle's form likes to make where
  it joins its parent: from its `:angle` metadata in degrees (180 is
  straight on), or straight on if it has none."
  [form]
  (let [a (:angle (meta form))]
    (if (number? a) (* (double a) (/ Math/PI 180.0)) Math/PI)))

(def ^:private start-angles
  "The angles particles start with, in degrees, some likelier than
  others: mostly straight on, often a turn, now and then a sharp one."
  [180 180 180 150 -150 150 -150 120 -120 90 -90])

(def trait-keys
  "The arms-race traits every particle carries, four to a particle in
  the soup's :traits array, in this order. A cell's traits are the
  average of its particles'."
  [:fang :shell :venom :tough])

(defn- with-shape
  "`form` with a `:stiff` and an `:angle` in its metadata, if it hadn't
  them: its kind's usual stiffness, give or take, and an angle in 30
  degree steps."
  [form r]
  (let [m (meta form)
        m (if (number? (:stiff m))
            m
            (let [v (+ (kind-stiffness (kind-of form)) (* 0.5 (- (r) 0.5)))]
              (assoc m :stiff (/ (Math/round (* 100.0 (max 0.05 (min 1.0 v)))) 100.0))))
        m (if (number? (:angle m)) m (assoc m :angle (rng/pick r start-angles)))
        ;; blocks of code carry a :stay: if one is a program's root, how
        ;; often a daughter stays tethered to its parent as a colony
        m (if (or (number? (:stay m)) (not (#{'do 'if 'when 'rep 'link} (nth kinds (kind-of form)))))
            m
            (assoc m :stay (if (< (r) 0.5) 0.0 (/ (Math/round (* 100.0 (* 0.5 (r)))) 100.0))))
        ]
    (lang/make-list (seq form) m)))

(declare program cluster-roots living-births cell-roots cell-traits race-sample)

(defn- founders
  "The soup with a birth for each seed cluster: founders, with no parent."
  [{:keys [n ^ints parent ^ints lin] :as world}]
  (assoc world :births
         (into {} (for [i (range n)
                        :when (and (neg? (aget parent i)) (pos? (aget lin i)))]
                    (let [l (aget lin i)]
                      [(dec l) {:lin l :gen 0 :tick 0 :parent nil :program nil
                                :self (program world i)}])))))

(defn- create*
  [seed aspect overrides]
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
                                            (conj laid {:form form :lin (inc k)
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
         rs-stiff (rng/stream seed 107)
         all    (mapv #(update % :form with-shape rs-stiff) (concat placed loose))
         xs (double-array (map #(wrap (:x %) W) all))
         ys (double-array (map #(wrap (:y %) H) all))
         parent (int-array (map #(or (:parent %) -1) all))
         children (reduce (fn [ch i] (let [p (aget parent i)]
                                       (if (neg? p) ch (update ch p conj i))))
                          (vec (repeat n [])) (range n))
         table (random-table (rng/stream seed 102))
         reactions (random-reactions (rng/stream seed 106))
         base  (fluid/background-modes (rng/stream seed 103) modes strength)
         fluid (fluid/make nx ny cell base)]
     {:seed seed :tick 0 :rules (assoc rs :table table :reactions reactions)
      :w W :h H :n n
      :x xs :y ys
      :vx (double-array n) :vy (double-array n)
      :energy (double-array n (double (get-in rs [:code :start])))
      :glow (double-array n)
      :heat (double-array n)
      :heading (double-array (map (fn [_] (* tau (r))) all))
      :forms (mapv :form all)
      :stiff (double-array (map #(stiffness (:form %)) all))
      :bend (double-array (map #(bend (:form %)) all))
      :kind (int-array (map #(kind-of (:form %)) all))
      :parent parent
      :children children
      :fluid (assoc-in fluid [:modes] (mapv #(update % :amp * (get-in rs [:water :current])) base))
      :base-modes base
      :formed 0 :broken 0 :reacted 0 :events []
      ;; copying: each seed cluster starts a lineage; loose particles
      ;; belong to none until they're copied into one
      :lin (int-array (map #(or (:lin %) 0) all))
      ;; arms-race traits: each seed cluster gets its own, mostly low;
      ;; loose particles carry none
      :traits (let [rt (rng/stream seed 108)
                    by-lin (into {} (for [l (distinct (keep :lin all))]
                                      [l (vec (for [_ trait-keys]
                                                (let [spread (double (get-in rs [:code :trait-seed] 0.3))]
                                                  (if (< (rt) 0.5) 0.0 (/ (Math/round (* 100.0 (* spread (rt)))) 100.0)))))]))]
                (double-array (mapcat #(if-let [l (:lin %)] (by-lin l) [0.0 0.0 0.0 0.0]) all)))
      :gen (int-array n)
      ;; every individual is a birth: the seed clusters are the first,
      ;; founders with no parent (birth id = lineage - 1), and every
      ;; particle of a cluster carries its birth id
      :born (int-array (map #(if-let [l (:lin %)] (dec l) -1) all))
      :births {}
      :jobs {} :copies 0 :divisions []
      :next-birth (reduce max 0 (map #(or (:lin %) 0) all))
      :next-lin (inc (reduce max 0 (map #(or (:lin %) 0) all)))}))

(defn create
  "A new chemistry soup from `seed`, shaped like a screen `aspect`
  (width/height) wide, with `overrides` merged into the rules. Starts
  with some seed programs whole, as bonded clusters, and the rest of the
  particles loose."
  ([seed aspect] (create seed aspect {}))
  ([seed aspect overrides]
   (founders (create* seed aspect overrides))))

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
;; Light: a few soft bright patches drifting slowly through the soup

(defn light-patches
  "Where the light patches are at the soup's current tick: [{:x :y :r :s}]."
  [{:keys [w h seed tick] :as world}]
  (let [n (get-in world [:rules :light :patches])]
    (vec (for [i (range n)]
           (let [r  (rng/stream seed 105 i)
                 fx (* 0.00011 (+ 0.4 (r)))
                 fy (* 0.00011 (+ 0.4 (r)))
                 px (* tau (r))
                 py (* tau (r))]
             {:x (wrap (+ (* w (r)) (* 0.5 w (Math/sin (+ px (* fx tick))))) w)
              :y (wrap (+ (* h (r)) (* 0.5 h (Math/sin (+ py (* fy tick))))) h)
              :r (* (+ 0.12 (* 0.1 (r))) (min w h))
              :s (+ 0.55 (* 0.45 (r)))})))))

(defn light-at
  "Light at (x, y), 0 to 1."
  [{:keys [w h] :as world} patches x y]
  (min 1.0
       (reduce (fn [acc {pr :r s :s px :x py :y}]
                 (let [dx (let [d (- x px)] (- d (* w (Math/round (double (/ d w))))))
                       dy (let [d (- y py)] (- d (* h (Math/round (double (/ d h))))))
                       d2 (+ (* dx dx) (* dy dy))]
                   (+ acc (* s (Math/exp (- (/ d2 (* 2 pr pr))))))))
               (double (get-in world [:rules :light :base]))
               patches)))

;; ---------------------------------------------------------------------
;; Running the code

(defn- facing
  "The way particle `i` points, as [ux uy]: toward its parent (so a
  chain points at its head), or for a head, away from its first child,
  or for a loose particle, its own heading."
  [^doubles xs ^doubles ys ^ints parent children ^doubles heading w h i]
  (let [p (aget parent i)
        o (if (>= p 0) p (first (nth children i)))]
    (if (nil? o)
      [(Math/cos (aget heading i)) (Math/sin (aget heading i))]
      (let [dx (- (aget xs o) (aget xs i))
            dx (- dx (* w (Math/round (double (/ dx w)))))
            dy (- (aget ys o) (aget ys i))
            dy (- dy (* h (Math/round (double (/ dy h)))))
            d  (max 1e-6 (Math/sqrt (+ (* dx dx) (* dy dy))))
            s  (if (>= p 0) 1.0 -1.0)]
        [(* s (/ dx d)) (* s (/ dy d))]))))

(defn- run-cluster!
  "Run the program of the cluster under `root` with a step budget, the
  way `lang/run` does, but with each action applied at the particle
  whose form it is. `ctx` holds the arrays to change."
  [{:keys [forms children ^ints parent ^doubles xs ^doubles ys ^doubles vx ^doubles vy
           ^doubles energy ^doubles glow ^doubles heading swirls light senses acts copiers biters
           shell w h tick C]} root]
  (let [steps (volatile! (:budget C))
        num   (fn [v] (if (number? v) v 0))
        clamp (fn [x lo hi] (max lo (min hi x)))]
    (letfn [(args [i] (concat (rest (nth forms i)) (map (fn [c] [::p c]) (nth children i))))
            (ev [i x]
              (cond
                (number? x) x
                (symbol? x) (sense i (name x))
                (vector? x) (call (second x))
                :else 0))
            (sense [i nm]
              (case nm
                "light"  (* 9 (light i))
                "energy" (aget energy i)
                "near"   (senses :near i)
                "flow"   (senses :flow i)
                "age"    (mod (/ tick 60.0) 10)
                "rnd"    (senses :rnd i)
                0))
            (ev-all [i xs] (reduce (fn [_ x] (ev i x)) 0 xs))
            (arg [i as k] (num (ev i (nth as k 0))))
            (push! [i fx fy]
              (aset vx i (+ (aget vx i) fx))
              (aset vy i (+ (aget vy i) fy)))
            (call [i]
              (if (<= @steps 0)
                0
                (do
                  (vswap! steps dec)
                  (let [form (nth forms i)
                        head (first form)
                        as   (vec (args i))
                        _    (when (symbol? head) (vswap! acts update (name head) (fnil inc 0)))]
                    (if-not (symbol? head)
                      (ev-all i as)
                      (case (name head)
                        ("do" "link") (ev-all i as)
                        "if"   (if (> (arg i as 0) 0) (ev i (nth as 1 0)) (ev i (nth as 2 0)))
                        "when" (if (> (arg i as 0) 0) (ev-all i (rest as)) 0)
                        "rep"  (let [k (clamp (Math/round (double (arg i as 0))) 0 4)]
                                 (reduce (fn [_ _] (ev-all i (rest as))) 0 (range k)))
                        "+"    (clamp (+ (arg i as 0) (arg i as 1)) -99 99)
                        "-"    (clamp (- (arg i as 0) (arg i as 1)) -99 99)
                        "*"    (clamp (* (arg i as 0) (arg i as 1)) -99 99)
                        "max"  (max (arg i as 0) (arg i as 1))
                        "min"  (min (arg i as 0) (arg i as 1))
                        "<"    (if (< (arg i as 0) (arg i as 1)) 1 0)
                        ">"    (if (> (arg i as 0) (arg i as 1)) 1 0)
                        ("light" "energy" "near" "flow" "age" "rnd") (sense i (name head))
                        "swim" (let [k (clamp (arg i as 0) 0 9)
                                     e (aget energy i)
                                     ;; a tired particle swims weakly
                                     k (* k (min 1.0 (/ e 1.0)))
                                     [ux uy] (facing xs ys parent children heading w h i)
                                     ;; and waves side to side as it goes
                                     wv (* (:wave C) k (Math/sin (+ (* (:wave-speed C) tick) (* 1.7 i))))
                                     ;; a shell weighs it down
                                     t  (* (:thrust C) k (- 1.0 (* (double (:shell-slow C 0.0)) (if shell (aget ^doubles shell i) 0.0))))]
                                 (push! i (- (* t ux) (* wv uy)) (+ (* t uy) (* wv ux)))
                                 (aset energy i (double (max 0.0 (- e (* (:swim-cost C) k)))))
                                 k)
                        "turn" (let [k (clamp (arg i as 0) -9 9)
                                     [ux uy] (facing xs ys parent children heading w h i)
                                     l (* (:lean C) k)]
                                 (aset heading i (+ (aget heading i) (* 0.02 k)))
                                 (push! i (* -1 l uy) (* l ux))
                                 k)
                        "eat"  (let [l (light i)]
                                 (aset energy i (double (min (:cap C) (+ (aget energy i) (* (:eat C) l)))))
                                 (* 9 l))
                        "glow" (let [k (clamp (arg i as 0) 0 9)]
                                 (aset glow i (max (aget glow i) (/ k 9.0)))
                                 k)
                        "stir" (let [k (clamp (arg i as 0) -9 9)]
                                 (vswap! swirls conj [(aget xs i) (aget ys i) (* (:stir C) k)])
                                 k)
                        ;; copying happens after every cluster has run
                        "copy" (do (vswap! copiers conj i) 1)
                        ;; biting happens after copying
                        "bite" (do (vswap! biters conj i) 1)
                        ;; bud and share wait for later
                        ("bud" "share") 0
                        ;; an unknown instruction still runs what's inside it
                        (ev-all i as)))))))]
      (call root))))

;; ---------------------------------------------------------------------
;; One tick

;; ---------------------------------------------------------------------
;; Copying

(defn- drift-form
  "A copy of `form`, not quite faithful: now and then a number shifts by
  one, and its :stiff drifts a little."
  [form r drift]
  (let [drift (double drift)
        items (map (fn [x] (if (and (number? x) (< (r) drift))
                             (if (< (r) 0.5) (inc x) (dec x))
                             x))
                   form)
        m (meta form)
        m (if (number? (:stiff m))
            (assoc m :stiff (/ (Math/round (* 100.0 (max 0.05 (min 1.0 (+ (:stiff m) (* drift (- (r) 0.5))))))) 100.0))
            m)
        m (if (number? (:stay m))
            (assoc m :stay (/ (Math/round (* 100.0 (max 0.0 (min 1.0 (+ (:stay m) (* 0.5 drift (- (r) 0.5))))))) 100.0))
            m)
        ;; the angle moves a step of 30 degrees either way, now and then
        m (if (and (number? (:angle m)) (< (r) drift))
            (let [a (+ (long (:angle m)) (if (< (r) 0.5) 30 -30))]
              (assoc m :angle (cond (> a 180) (- a 360) (<= a -180) (+ a 360) :else a)))
            m)]
    (lang/make-list items m)))

(defn- copy-plan
  "The parts to build a copy of `program` from, [{:form :parent}], root
  first: the program taken apart, with mistakes. A part may be left out
  (with all that hangs off it), an extra part may go in, and every form
  drifts a little."
  [program r C]
  (let [parts (decompose program)
        drop (double (:drop C)) extra (double (:extra C))
        kept (reduce (fn [{:keys [plan index]} [k [form parent]]]
                       (let [p (when parent (get index parent))]
                         (if (or (and parent (nil? p)) (and parent (< (r) drop)))
                           {:plan plan :index index}
                           {:plan (conj plan {:form (drift-form form r (:drift C)) :parent p})
                            :index (assoc index k (count plan))})))
                     {:plan [] :index {}}
                     (map-indexed vector parts))
        plan (:plan kept)]
    (if (< (r) extra)
      (conj plan {:form (rng/pick r form-pool) :parent (long (* (r) (count plan)))})
      plan)))

(defn- loose?
  [^ints parent children ^doubles heat claimed q]
  (and (neg? (aget parent q)) (empty? (nth children q)) (< (aget heat q) 1.0)
       (not (contains? claimed q))))

(defn- root-of*
  [^ints parent i]
  (loop [i (int i) k 0]
    (let [p (aget parent i)] (if (or (neg? p) (> k 10000)) i (recur p (inc k))))))

(defn- nearest-loose
  "The nearest free particle to (x, y) within `reach`, of kind `k` (any
  kind if `k` is nil): [index distance dx dy] or nil. Free means loose,
  or, if `steal` is set, a leaf at the end of some other cluster than
  `own` (those count as a bit further off, so a loose one wins)."
  [{:keys [^doubles x0 ^doubles y0 ^ints kind ^ints cells ^ints heads ^ints nxt gx gy w h
           parent heat]} kids claimed x y k reach own steal]
  (let [w (double w) h (double h) gx (long gx) gy (long gy)
        hw (/ w 2) hh (/ h 2)
        ci (min (dec gx) (long (Math/floor (* gx (/ (double x) w)))))
        cj (min (dec gy) (long (Math/floor (* gy (/ (double y) h)))))
        best (volatile! nil)
        ;; how many cells out to look, without seeing a cell twice
        ring (min (long (Math/ceil (/ (double reach) (/ w gx))))
                  (quot (dec gx) 2) (quot (dec gy) 2))
        span (inc (* 2 ring))]
    (dotimes [dj span]
      (dotimes [di span]
        (let [cx (mod (+ ci di (- ring)) gx) cy (mod (+ cj dj (- ring)) gy)]
          (loop [q (long (aget heads (+ cx (* gx cy))))]
            (when (>= q 0)
              (when (and (or (nil? k) (== (aget kind q) (long k)))
                         (or (loose? parent kids heat claimed q)
                             (and steal (>= (aget ^ints parent q) 0) (empty? (nth kids q))
                                  (not (contains? claimed q))
                                  (not= (root-of* parent q) own))))
                (let [dx (- (aget x0 q) x)
                      dx (if (> dx hw) (- dx w) (if (< dx (- hw)) (+ dx w) dx))
                      dy (- (aget y0 q) y)
                      dy (if (> dy hh) (- dy h) (if (< dy (- hh)) (+ dy h) dy))
                      d  (Math/sqrt (+ (* dx dx) (* dy dy)))
                      rank (if (neg? (aget ^ints parent q)) d (* 1.5 d))]
                  (when (and (< d reach) (or (nil? @best) (< rank (nth @best 4))))
                    (vreset! best [q d dx dy rank]))))
              (recur (long (aget nxt q))))))))
    @best))

(defn- sdelta
  "`d` folded the short way round a ring of `size`."
  [d size]
  (let [d (double d) size (double size) hs (/ size 2)]
    (cond (> d hs) (- d size) (< d (- hs)) (+ d size) :else d)))

(defn centre
  "The middle of particles `members`, the short way round the wrap: [x y]."
  [^doubles xs ^doubles ys members w h]
  (let [r (first members)
        x0 (aget xs r) y0 (aget ys r)
        k (double (count members))]
    (loop [ms (rest members) sx 0.0 sy 0.0]
      (if-let [q (first ms)]
        (recur (rest ms) (+ sx (sdelta (- (aget xs q) x0) w)) (+ sy (sdelta (- (aget ys q) y0) h)))
        [(wrap (+ x0 (/ sx k)) w) (wrap (+ y0 (/ sy k)) h)]))))

(defn- prune-births
  "The family tree, trimmed: births whose clusters are gone are marked
  with the tick they were last seen gone, and after :fade ticks they go,
  unless something living descends from them. A long-dead ancestor with
  only one line coming down from it is folded away (that line then hangs
  from its grandparent), so the tree keeps its branch points and stays
  small. Past :tree-max births, the longest-dead leaves go first."
  [births alive tick {:keys [fade tree-max]}]
  (let [fade (long fade)
        b (reduce-kv (fn [m id rec]
                       (cond (contains? alive id) (if (:died rec) (assoc m id (dissoc rec :died)) m)
                             (:died rec) m
                             :else (assoc m id (assoc rec :died tick))))
                     births births)
        recent? (fn [rec] (or (nil? (:died rec)) (< (- (long tick) (long (:died rec))) fade)))
        kept (loop [todo (keep (fn [[id rec]] (when (recent? rec) id)) b) kept (transient #{})]
               (if-let [id (first todo)]
                 (if (contains? kept id)
                   (recur (rest todo) kept)
                   (let [p (:parent (get b id))]
                     (recur (if (and p (contains? b p)) (cons p (rest todo)) (rest todo))
                            (conj! kept id))))
                 (persistent! kept)))
        b (select-keys b kept)
        nkids (frequencies (keep (fn [[_ rec]] (when (contains? b (:parent rec)) (:parent rec))) b))
        fold (into #{} (keep (fn [[id rec]]
                               (when (and (not (recent? rec)) (:parent rec) (contains? b (:parent rec))
                                          (= 1 (get nkids id 0)))
                                 id)))
                   b)
        b (if (empty? fold)
            b
            (reduce-kv (fn [m id rec]
                         (if (contains? fold id)
                           (dissoc m id)
                           (let [p (loop [p (:parent rec)]
                                     (if (contains? fold p) (recur (:parent (get b p))) p))]
                             (if (= p (:parent rec)) m (assoc m id (assoc rec :parent p))))))
                       b b))
        extra (- (count b) (long tree-max))]
    (if (pos? extra)
      (let [parents (into #{} (keep :parent) (vals b))
            dead-leaves (->> b
                             (filter (fn [[id rec]] (and (:died rec) (not (contains? parents id)))))
                             (sort-by (fn [[id rec]] [(:died rec) id]))
                             (map key)
                             (take extra))]
        (apply dissoc b dead-leaves))
      b)))

(defn- copy!
  "Step 3b of `step`: every particle that ran `copy` this tick works on
  its copy. A new copy starts from a plan of its cluster's program (with
  mistakes); then each tick it reaches for a loose particle of the kind
  the next part needs, near where that part goes, draws it in, and
  bonds it into place when it's close, paying energy for each. A part
  it can't find in time is left out. Every part of a copy takes the
  copier's lineage and the next generation.

  While a copy grows, a soft tie keeps it beside its parent, close
  enough that the two read as one cell dividing; when it's done the two
  are pushed gently apart and the copy is born: a new entry in the
  family tree, under its parent's. Returns the soup's new copying
  state."
  [{:keys [r C tick copiers jobs ^ints parent children forms ^ints kind ^doubles energy
           ^doubles x0 ^doubles y0 ^doubles vx ^doubles vy ^doubles stiff w h
           ^ints lin ^ints gen ^ints born births next-birth next-lin touch2 ^doubles bends
           copies divisions traits ^doubles carried]
    :as ctx}]
  (let [C C
        cost (double (:copy-cost C))
        grab (double (:grab C))
        close (Math/sqrt (* 4.0 (double touch2)))
        jobs (volatile! jobs)
        births (volatile! births)
        next-birth (volatile! next-birth)
        next-lin (volatile! next-lin)
        copies (volatile! copies)
        divisions (volatile! divisions)
        claimed (volatile! (into #{} (mapcat (fn [[c j]] (cons c (remove nil? (:got j))))) @jobs))
        members (fn [root] (cluster {:children @children} root))
        ;; a new entry in the family tree
        birth! (fn [rec]
                 (let [id @next-birth]
                   (vswap! next-birth inc)
                   (vswap! births assoc id (assoc rec :tick tick))
                   id))
        ;; push the copy and its parent apart, along the line between them
        split! (fn [pm cm]
                 (let [[px py] (centre x0 y0 pm w h)
                       [qx qy] (centre x0 y0 cm w h)
                       dx (sdelta (- qx px) w) dy (sdelta (- qy py) h)
                       d (max 1e-6 (Math/sqrt (+ (* dx dx) (* dy dy))))
                       s (double (:split C))
                       ux (* s (/ dx d)) uy (* s (/ dy d))]
                   (doseq [q cm] (aset vx (int q) (+ (aget vx (int q)) ux)) (aset vy (int q) (+ (aget vy (int q)) uy)))
                   (doseq [q pm] (aset vx (int q) (- (aget vx (int q)) ux)) (aset vy (int q) (- (aget vy (int q)) uy)))
                   [(wrap (+ px (/ dx 2)) w) (wrap (+ py (/ dy 2)) h)]))
        link-k (long (kind-index 'link))
        ;; keep the daughter: a link (a loose one near them, or a loose
        ;; particle turned into one) takes the parent and the copy as
        ;; its two cells. True if it found one
        tether! (fn [c pr cr mx my lin-l pb stay]
                  (let [reach (* 0.5 grab)
                        found (or (nearest-loose ctx @children @claimed mx my link-k reach pr false)
                                  (nearest-loose ctx @children @claimed mx my nil reach pr false))]
                    (when found
                      (let [q (int (first found))]
                        (when-not (== (aget kind q) link-k)
                          (let [f (lang/make-list '(link) {:stiff 0.5 :angle 180 :stay stay})]
                            (aset kind q (int link-k))
                            (vswap! forms assoc q f)
                            (aset stiff q (double (stiffness f)))
                            (aset bends q (double (bend f)))))
                        (aset parent (int pr) q)
                        (aset parent (int cr) q)
                        (vswap! children assoc q [(int pr) (int cr)])
                        (aset lin q (int lin-l))
                        (aset gen q (aget gen (int pr)))
                        (aset born q (int pb))
                        (aset energy c (- (aget energy c) (double (:link-cost C))))
                        (vswap! claimed conj q)
                        true))))
        finish! (fn [c]
                  (let [{:keys [got lin gen pb] template :program} (get @jobs c)
                        parts (remove nil? got)
                        root (first got)]
                    (when (and root (>= (count parts) 2))
                      (let [id (birth! {:program template
                                        :self (program {:forms @forms :children @children} root)
                                        :lin lin :gen gen
                                        :parent (when (contains? @births pb) pb)})]
                        (vswap! copies inc)
                        (doseq [q parts] (aset born (int q) (int id)))
                        ;; the two cells part; now and then (as often as
                        ;; the template's :stay says) they stay tethered
                        ;; by a link, as a colony
                        (let [pr (root-of* parent c) cr (root-of* parent root)]
                          (when (not= pr cr)
                            (let [pm (members pr) cm (members cr)
                                  [px py] (centre x0 y0 pm w h)
                                  [qx qy] (centre x0 y0 cm w h)
                                  mx (wrap (+ px (/ (sdelta (- qx px) w) 2)) w)
                                  my (wrap (+ py (/ (sdelta (- qy py) h) 2)) h)
                                  stay (let [v (:stay (meta template))] (if (number? v) (double v) 0.0))
                                  stayed? (and (pos? stay) (< (r) stay)
                                               (>= (aget energy c) (double (:link-cost C)))
                                               (tether! c pr cr mx my lin (or pb -1) stay))]
                              (when-not stayed? (split! pm cm))
                              (vswap! divisions (fn [ds] (vec (take-last 32 (conj ds [tick c root mx my lin]))))))))))
                    (vswap! jobs dissoc c)))]
    ;; copies that have taken too long end with what they've got
    (doseq [[c j] @jobs]
      (when (> (- tick (:start j)) (max (:lifetime C) (* 150 (count (:plan j)))))
        (finish! c)))
    ;; a copy, once started, goes on by itself while the particle that
    ;; started it is still a copier
    (doseq [c (distinct (concat copiers (sort (keys @jobs))))]
      (let [c (int c)]
        (when (and (get @jobs c) (not= 'copy (nth kinds (aget kind c))))
          (finish! c))
        ;; start a copy
        (when (and (not (get @jobs c)) (some #{c} copiers))
          (let [root (root-of* parent c)
                ms (members root)
                size (count ms)
                ;; the biggest cell in it (a colony's cells count apart)
                cell-max (->> ms
                              (map (fn [q] (loop [q (int q) k 0]
                                             (let [p (aget parent q)]
                                               (if (or (neg? p) (== (aget kind p) link-k) (> k 10000))
                                                 q (recur p (inc k)))))))
                              frequencies vals (reduce max 0))]
            (when (and (<= 2 size (:max-colony C 72)) (<= cell-max (:max-copy C))
                       (>= (aget energy c) (* 2 cost)))
              ;; (a plan that's lost all but its root isn't worth building)
              (let [program (program {:forms @forms :children @children} root)
                    l (if (pos? (aget lin root))
                        (aget lin root)
                        ;; a cluster that came together by chance founds a lineage
                        (let [l @next-lin]
                          (vswap! next-lin inc)
                          (doseq [q (members root)] (aset lin (int q) (int l)))
                          l))
                    ;; the parent's own entry in the family tree; one that
                    ;; has none (it came together by chance, or its
                    ;; entry's been forgotten) gets one now, with no parent
                    pb (let [b (aget born root)]
                         (if (and (>= b 0) (contains? @births b))
                           b
                           (let [id (birth! {:program nil :self program :lin l
                                             :gen (aget gen root) :parent nil})]
                             (doseq [q (members root)] (aset born (int q) (int id)))
                             id)))]
                (vswap! jobs assoc c {:plan (let [pl (copy-plan program r C)] (if (< (count pl) 2) [] pl)) :got [] :wait 0 :start tick :slip? false
                                      :program program :lin l :gen (inc (aget gen root)) :pb pb
                                      ;; the copy's traits: its parent's cell's, each
                                      ;; drifted a little
                                      :traits (let [step (double (:trait-step C 0.12))]
                                                (mapv (fn [k] (let [^doubles a (get traits k)
                                                                    v (+ (if a (aget a c) 0.0) (* step (- (r) 0.5)))]
                                                                (/ (Math/round (* 1000.0 (max 0.0 (min 1.0 v)))) 1000.0)))
                                                      trait-keys))})))))
        ;; work on it
        (when-let [{:keys [plan got wait] jl :lin jg :gen :as job} (get @jobs c)]
          (let [s (count got)]
            (if (or (>= s (count plan)) (and (pos? s) (nil? (first got))))
              (finish! c)
              (let [{:keys [form] p :parent} (nth plan s)
                    anchor (if p (nth got p) c)]
                (if (nil? anchor)
                  ;; what it hangs from was left out, so it is too
                  (vswap! jobs update c assoc :got (conj got nil) :wait 0 :slip? (< (r) (double (:slip C))))
                  (let [k (kind-of form)
                        slip? (:slip? job)
                        own   (root-of* parent c)
                        found (nearest-loose ctx @children @claimed (aget x0 anchor) (aget y0 anchor)
                                             (when-not slip? k) grab own (:steal C))
                        room? (or (nil? p)
                                  (< (count (nth @children anchor)) (valence (aget kind anchor))))]
                    (cond
                      (not room?)
                      (vswap! jobs update c assoc :got (conj got nil) :wait 0 :slip? (< (r) (double (:slip C))))

                      (and found (< (double (second found)) close) (>= (aget energy c) cost))
                      (let [q (int (first found))
                            old (aget parent q)]
                        (aset energy c (- (aget energy c) cost))
                        ;; a part taken from another cluster leaves it
                        (when (>= old 0)
                          (aset parent q -1)
                          (vswap! children update old (fn [cs] (filterv #(not= q %) cs))))
                        (when p
                          (aset parent q (int anchor))
                          (vswap! children update anchor conj q))
                        ;; the right kind takes on the template's form;
                        ;; a wrong one keeps its own (a mutation)
                        (when (== (aget kind q) k)
                          (vswap! forms assoc q form)
                          (aset stiff q (double (stiffness form)))
                          (aset bends q (double (bend form))))
                        (aset lin q (int jl))
                        (aset gen q (int jg))
                        (when carried
                          (dotimes [k 4] (aset carried (+ k (* 4 q)) (double (nth (:traits job) k 0.0)))))
                        (aset born q -1)
                        (vswap! claimed conj q)
                        (vswap! jobs update c assoc :got (conj got q) :wait 0 :slip? (< (r) (double (:slip C)))))

                      found
                      (let [[q d dx dy] found
                            q (int q) t (/ (double (:tug C)) (max 1.0 (double d)))]
                        (aset vx q (- (aget vx q) (* t (double dx))))
                        (aset vy q (- (aget vy q) (* t (double dy))))
                        (vswap! jobs update c assoc :wait (inc wait)))

                      (> wait (:patience C))
                      (vswap! jobs update c assoc :got (conj got nil) :wait 0 :slip? (< (r) (double (:slip C))))

                      :else
                      (vswap! jobs update c assoc :wait (inc wait)))))))))))
    ;; the tie: each growing copy is held beside its parent, their
    ;; middles about :apart × (√parent size + √copy size) apart
    (let [apart (double (:apart C)) tie (double (:tie C))]
      (doseq [[c {:keys [got]}] @jobs]
        (when-let [ch (first got)]
          (let [pr (root-of* parent c) cr (root-of* parent ch)]
            (when (not= pr cr)
              (let [pm (members pr) cm (members cr)
                    [px py] (centre x0 y0 pm w h)
                    [qx qy] (centre x0 y0 cm w h)
                    dx (sdelta (- qx px) w) dy (sdelta (- qy py) h)
                    d (max 1e-6 (Math/sqrt (+ (* dx dx) (* dy dy))))
                    rest-d (* apart (+ (Math/sqrt (count pm)) (Math/sqrt (count cm))))
                    a (max -0.3 (min 0.3 (* tie (- d rest-d))))
                    ux (* a (/ dx d)) uy (* a (/ dy d))]
                (doseq [q cm] (aset vx (int q) (- (aget vx (int q)) ux)) (aset vy (int q) (- (aget vy (int q)) uy)))
                (doseq [q pm] (aset vx (int q) (+ (aget vx (int q)) ux)) (aset vy (int q) (+ (aget vy (int q)) uy)))))))))
    ;; the family tree, trimmed now and then
    (let [b @births
          b (if (zero? (mod tick 30))
              (let [alive (-> (living-births {:n (alength parent) :parent parent :born born :kind kind})
                              (into (keep :pb) (vals @jobs)))]
                (prune-births b alive tick C))
              b)]
      {:jobs @jobs :births b :next-birth @next-birth :next-lin @next-lin
       :copies @copies :divisions @divisions})))

(defn- nearest-prey
  "The nearest particle within `reach` of particle `i` that's in another
  cluster and another lineage, not hot and not part of a copy under way:
  its index, or nil."
  [{:keys [^doubles x0 ^doubles y0 ^ints heads ^ints nxt gx gy w h ^ints lin ^doubles heat]}
   ^ints parent claimed i own reach]
  (let [w (double w) h (double h) gx (long gx) gy (long gy)
        x (aget x0 i) y (aget y0 i)
        ci (min (dec gx) (long (Math/floor (* gx (/ x w)))))
        cj (min (dec gy) (long (Math/floor (* gy (/ y h)))))
        my-lin (aget lin i)
        best (volatile! nil)
        ring (if (and (> gx 2) (> gy 2)) 1 0)]
    (doseq [dj (range (- ring) (inc ring)) di (range (- ring) (inc ring))]
      (loop [q (long (aget heads (+ (mod (+ ci di) gx) (* gx (mod (+ cj dj) gy)))))]
        (when (>= q 0)
          (when (and (not (contains? claimed q))
                     (< (aget heat q) 1.0)
                     (or (zero? my-lin) (not= my-lin (aget lin q)))
                     (not= own (root-of* parent q)))
            (let [dx (sdelta (- (aget x0 q) x) w) dy (sdelta (- (aget y0 q) y) h)
                  d (Math/sqrt (+ (* dx dx) (* dy dy)))]
              (when (and (< d reach) (or (nil? @best) (< d (second @best))))
                (vreset! best [q d]))))
          (recur (long (aget nxt q))))))
    (first @best)))

(defn- bite!
  "Step 3c of `step`: every particle that ran `bite` this tick may bite
  the nearest particle of another lineage close by, for a little energy.
  It takes one piece: a small branch, or the whole of a small cluster,
  in one go; from anything bigger, just a tip (or, if it bites where a
  link holds a cell, it cuts the tether and the cell drifts free). Most
  pieces are digested: they fall apart into loose particles, hot for a
  moment, and their energy goes to the biter. Now and then an intact
  branch is grafted on whole instead, joining the biter's cluster and
  lineage, code and all. Returns what happened."
  [{:keys [r C tick biters jobs ^ints parent children forms ^ints kind ^doubles energy
           ^doubles heat ^doubles x0 ^doubles y0 ^doubles vx ^doubles vy w h
           ^ints lin ^ints gen ^ints born traits ^doubles carried]
    :as ctx}]
  (let [C C
        link-k (long (kind-index 'link))
        claimed (into #{} (mapcat (fn [[c j]] (cons c (remove nil? (:got j))))) jobs)
        bites (volatile! [])
        bitten (volatile! 0)
        grafted (volatile! 0)
        cut (volatile! 0)
        blocked (volatile! 0)
        stung (volatile! 0)
        zero (double-array (alength parent))
        ^doubles fang (or (:fang traits) zero) ^doubles shell (or (:shell traits) zero)
        ^doubles venom (or (:venom traits) zero) ^doubles tough (or (:tough traits) zero)
        cost (double (:bite-cost C))
        members (fn [q] (cluster {:children @children} q))
        detach! (fn [q]
                  (let [p (aget parent q)]
                    (when (>= p 0)
                      (aset parent q -1)
                      (vswap! children update p (fn [cs] (filterv #(not= q %) cs))))))]
    (doseq [i biters]
      (let [i (int i)]
        (when (and (>= (aget energy i) cost) (< (r) (double (:bite-rate C))))
          (aset energy i (- (aget energy i) cost))
          (let [own (root-of* parent i)]
            (when-let [q (nearest-prey ctx parent claimed i own (double (:bite-reach C)))]
              (if (>= (r) (max 0.03 (min 0.97 (+ 0.5 (* (double (:bite-edge C 2.0))
                                                         (- (aget fang i) (aget shell (int q))))))))
                ;; its shell turns the bite
                (do (vswap! blocked inc)
                    (vswap! bites conj [tick (aget x0 q) (aget y0 q) :blocked]))
              (let [q (int q)
                    ;; the prey's venom, before it's taken apart
                    sting (* (aget venom q) (- 1.0 (aget tough i)))
                    small (long (:bite-size C))
                    whole (members (root-of* parent q))
                    sub (members q)
                    tethered? (let [p (aget parent q)] (and (>= p 0) (== (aget kind p) link-k)))
                    ;; the piece: the whole of a small cluster, a small
                    ;; branch, or the tip at the end of a big one
                    piece (cond (<= (count whole) small) whole
                                (<= (count sub) small) sub
                                tethered? nil
                                :else (members (loop [t q] (if-let [c (peek (nth @children t))] (recur c) t))))
                    p0 (first piece)
                    d2 (fn [a] (let [dx (sdelta (- (aget x0 a) (aget x0 p0)) w)
                                     dy (sdelta (- (aget y0 a) (aget y0 p0)) h)]
                                 (+ (* dx dx) (* dy dy))))
                    ;; where on the biter a graft could go: a particle
                    ;; with room, close enough to hold it
                    host (when (and piece (>= (count piece) 2) (< (r) (double (:graft C))))
                           (->> (members own)
                                (filter #(< (count (nth @children %)) (valence (aget kind %))))
                                (filter #(< (d2 %) 576.0))
                                (sort-by d2)
                                first))]
                (cond
                  ;; a bite at a tether cuts it
                  (nil? piece)
                  (do (detach! q) (vswap! cut inc)
                      (vswap! bites conj [tick (aget x0 q) (aget y0 q) :cut]))

                  ;; graft an intact branch on whole, where the biter has room
                  host
                  (let [host (int host)]
                    (detach! p0)
                    (aset parent p0 host)
                    (vswap! children update host conj p0)
                    (doseq [k piece]
                      (aset lin (int k) (aget lin own))
                      (aset gen (int k) (aget gen own))
                      (aset born (int k) (aget born own))
                      ;; it takes on the biter's traits too
                      (when carried
                        (dotimes [t 4]
                          (aset carried (+ t (* 4 (int k))) (aget carried (+ t (* 4 i)))))))
                    (vswap! grafted inc)
                    (vswap! bites conj [tick (aget x0 p0) (aget y0 p0) :graft]))

                  ;; digest it
                  :else
                  (let [gain (+ (* (double (:bite-gain C)) (count piece))
                                (* 0.5 (reduce + (map #(aget energy (int %)) piece))))]
                    (detach! p0)
                    (doseq [k piece]
                      (let [k (int k)]
                        (doseq [c (nth @children k)] (aset parent (int c) -1))
                        (vswap! children assoc k [])
                        (aset parent k -1)
                        (aset energy k (* 0.5 (aget energy k)))
                        ;; digested: what it was is gone, its lineage too
                        (when carried (dotimes [t 4] (aset carried (+ t (* 4 k)) 0.0)))
                        (aset lin k 0)
                        (aset born k -1)
                        (aset heat k (max (aget heat k) (double (:digest-heat C))))
                        ;; the bits scatter a little
                        (aset vx k (+ (aget vx k) (- (r) 0.5)))
                        (aset vy k (+ (aget vy k) (- (r) 0.5)))))
                    (aset energy i (min (double (:cap C)) (+ (aget energy i) gain)))
                    (vswap! bitten + (count piece))
                    (vswap! bites conj [tick (aget x0 p0) (aget y0 p0) :digest])
                    ;; a venomous meal stings: the biter loses energy, and
                    ;; may lose the limb it bit with
                    (when (> sting 0.01)
                      (aset energy i (max 0.0 (- (aget energy i) (* (double (:sting C 2.0)) sting (count piece)))))
                      (vswap! stung inc)
                      (when (< (r) sting)
                        (detach! i))
                      (vswap! bites conj [tick (aget x0 i) (aget y0 i) :stung])))))))))))
    {:bites @bites :bitten @bitten :grafted @grafted :cut @cut :blocked @blocked :stung @stung}))

;; ---------------------------------------------------------------------
;; Angles: bonds keep to their particles' angles

(defn- wrap-angle [a]
  (let [a (double a)]
    (- a (* tau (Math/floor (/ (+ a Math/PI) tau))))))

(defn- bend!
  "Turn each particle's bonds toward the angles they like, softly.
  Around a particle, its children are taken in the order they sit
  around it, starting from the way back to its parent, and spread
  evenly round the far side; each child's own angle (its `bend`, 180
  degrees being straight on) turns its place in that spread. A root has
  no parent, so its children spread round all of it from the first. Each
  correction is a sideways push on the child, the opposite on the
  particle the angle is measured from, and the balance on the joint, so
  nothing drifts off by itself."
  [{:keys [n ^doubles x0 ^doubles y0 ^doubles vx ^doubles vy ^ints parent children
           ^doubles bends k w h ^ints kind]}]
  (let [k (double k) w (double w) h (double h) hw (/ w 2) hh (/ h 2)
        dir (fn [i j]
              (let [dx (- (aget x0 j) (aget x0 i))
                    dx (if (> dx hw) (- dx w) (if (< dx (- hw)) (+ dx w) dx))
                    dy (- (aget y0 j) (aget y0 i))
                    dy (if (> dy hh) (- dy h) (if (< dy (- hh)) (+ dy h) dy))]
                (Math/atan2 dy dx)))
        push! (fn [q a f]
                ;; a push of size f at right angles to direction a
                (aset vx q (+ (aget vx q) (* f (- (Math/sin a)))))
                (aset vy q (+ (aget vy q) (* f (Math/cos a)))))]
    (when (pos? k)
      (dotimes [p n]
        (let [lk (long (kind-index 'link))
              ;; tethers keep no angles: a link's cells hang where they
              ;; like, and a cell measures its angles as if it had no parent
              link? (and kind (== (aget kind p) lk))
              kids (if link? [] (nth children p))
              m (count kids)
              pp (let [q (aget parent p)] (if (and kind (>= q 0) (== (aget kind q) lk)) -1 q))]
          (when (and (pos? m) (or (>= pp 0) (> m 1)))
            (let [;; the way everything is measured from
                  ref-q (if (>= pp 0) pp (first kids))
                  ref (dir p ref-q)
                  ;; the children in the order they sit around p
                  around (sort-by second (map (fn [c] [c (mod (- (dir p c) ref) tau)]) kids))
                  around (if (>= pp 0) around (rest around))
                  slots (if (>= pp 0) (inc m) m)]
              (doseq [[s [c _]] (map-indexed vector around)]
                (let [c (int c)
                      ;; its place in an even spread, turned by its own angle
                      place (* tau (/ (double (if (>= pp 0) (inc s) (inc s))) slots))
                      want (+ ref place (- (aget bends c) Math/PI))
                      now  (dir p c)
                      e    (wrap-angle (- want now))
                      f    (* k e)
                      g    (* -0.5 f)]
                  (push! c now f)
                  (push! ref-q ref g)
                  ;; the joint takes the rest, so the pushes add up to nothing
                  (aset vx p (- (aget vx p) (* f (- (Math/sin now))) (* g (- (Math/sin ref)))))
                  (aset vy p (- (aget vy p) (* f (Math/cos now)) (* g (Math/cos ref)))))))))))))

;; ---------------------------------------------------------------------
;; Stirring: what a person does to the soup

(def wave-speed
  "How fast a tap's ring spreads, in world units a tick."
  3.0)

(def wave-life
  "How many ticks a tap's ring lasts."
  70)

(defn wave-radius [{:keys [age]}] (* wave-speed age))

(defn- push-waves!
  "Every ring sent out by a tap shoves the particles at its edge
  outward, weaker as it spreads. Returns the rings one tick older, and
  any new ones from `inputs`."
  [waves inputs n ^doubles x0 ^doubles y0 ^doubles vx ^doubles vy w h]
  (let [w (double w) h (double h) hw (/ w 2) hh (/ h 2)]
    (doseq [{:keys [x y s] :as wave} waves]
      (let [x (double x) y (double y)
            rad (wave-radius wave)
            k (* (double s) (- 1.0 (/ (double (:age wave)) wave-life)))]
        (dotimes [q n]
          (let [dx (- (aget x0 q) x)
                dx (if (> dx hw) (- dx w) (if (< dx (- hw)) (+ dx w) dx))
                dy (- (aget y0 q) y)
                dy (if (> dy hh) (- dy h) (if (< dy (- hh)) (+ dy h) dy))
                d  (Math/sqrt (+ (* dx dx) (* dy dy)))
                off (Math/abs (- d rad))]
            (when (and (< off 10.0) (> d 1e-6))
              (let [f (/ (* k (- 1.0 (/ off 10.0))) d)]
                (aset vx q (+ (aget vx q) (* f dx)))
                (aset vy q (+ (aget vy q) (* f dy)))))))))
    (into (vec (keep (fn [wave] (let [a (inc (:age wave))] (when (< a wave-life) (assoc wave :age a))))
                     waves))
          (keep (fn [[what x y s]] (when (= what :poke) {:x x :y y :s s :age 0})) inputs))))

(defn stir
  "The soup with a push on its water at world point (x, y), by (fx, fy):
  a finger dragging through it. Takes effect on the next tick."
  [world x y fx fy]
  (update world :inputs (fnil conj []) [:push x y fx fy]))

(defn poke
  "The soup with a tap at world point (x, y), of strength `s`: a ring
  spreads out from it and shoves the particles it passes. Takes effect
  on the next tick."
  [world x y s]
  (update world :inputs (fnil conj []) [:poke x y s]))

(defn cluster-roots
  "For each particle, the root of its cluster."
  [n ^ints parent]
  (let [root (int-array n -1)]
    (dotimes [i n]
      (when (neg? (aget root i))
        (let [path (loop [q i path []]
                     (let [p (aget parent q)]
                       (if (or (neg? p) (>= (aget root q) 0))
                         (conj path q)
                         (recur p (conj path q)))))
              top  (peek path)
              r    (if (>= (aget root top) 0) (aget root top) top)]
          (doseq [q path] (aset root (int q) (int r))))))
    root))

(defn cell-roots
  "For each particle, the root of its cell: its cluster, cut at every
  link's tethers (so each cell a link holds is a cell of its own, and a
  link at a cluster's root is a cell of one)."
  [n ^ints parent ^ints kind]
  (let [lk (long (kind-index 'link))
        out (int-array n -1)]
    (dotimes [i n]
      (when (neg? (aget out i))
        (let [path (loop [q i path []]
                     (let [p (aget parent q)]
                       (if (or (neg? p) (== (aget kind p) lk) (>= (aget out q) 0))
                         (conj path q)
                         (recur p (conj path q)))))
              top (peek path)
              r (if (>= (aget out top) 0) (aget out top) top)]
          (doseq [q path] (aset out (int q) (int r))))))
    out))

(defn cell-traits
  "Each particle's arms-race traits as its cell has them, the average of
  what the cell's particles carry (`carried`, four to a particle):
  {:cells (cell roots) :fang :shell :venom :tough}, each an array by
  particle."
  [n parent kind ^doubles carried]
  (let [n (long n)
        ^ints cells (cell-roots n parent kind)
        ^doubles sums (double-array (* 4 n))
        ^ints counts (int-array n)
        arrs (mapv (fn [_] (double-array n)) trait-keys)]
    (when carried
      (dotimes [i n]
        (let [c (aget cells i)]
          (aset counts c (inc (aget counts c)))
          (dotimes [k 4]
            (aset sums (+ k (* 4 c)) (+ (aget sums (+ k (* 4 c))) (aget carried (+ k (* 4 i))))))))
      (dotimes [i n]
        (let [c (aget cells i) m (double (aget counts c))]
          (dotimes [k 4]
            (aset ^doubles (nth arrs k) i (/ (aget sums (+ k (* 4 c))) m))))))
    (zipmap (cons :cells trait-keys) (cons cells arrs))))

(defn race-sample
  "How the arms race stands: [tick hunters prey fang tough shell venom
  fanged shelled venomous], counting cells of two or more particles that
  belong to a lineage. The last three count cells with that trait at
  0.15 or more (fanged ones among hunters). Hunters are cells with a
  `bite` in them; their fang and tough are averaged over hunters, and
  shell and venom over everyone else."
  [tick {:keys [^ints cells ^doubles fang ^doubles shell ^doubles venom ^doubles tough]} ^ints kind ^ints lin]
  (let [n (alength cells)
        bk (long (kind-index 'bite))
        size (int-array n)
        bites (int-array n)]
    (dotimes [i n]
      (let [c (aget cells i)]
        (aset size c (inc (aget size c)))
        (when (== (aget kind i) bk) (aset bites c 1))))
    (loop [c 0 nh 0 np 0 f 0.0 t 0.0 sh 0.0 v 0.0 nf 0 ns 0 nv 0]
      (if (< c n)
        ;; (families only: cells of a lineage, not chance clumps)
        (if (and (== (aget cells c) c) (>= (aget size c) 2) (or (nil? lin) (pos? (aget lin c))))
          (let [ns (if (>= (aget shell c) 0.15) (inc ns) ns)
                nv (if (>= (aget venom c) 0.15) (inc nv) nv)]
            (if (pos? (aget bites c))
              (recur (inc c) (inc nh) np (+ f (aget fang c)) (+ t (aget tough c)) sh v
                     (if (>= (aget fang c) 0.15) (inc nf) nf) ns nv)
              (recur (inc c) nh (inc np) f t (+ sh (aget shell c)) (+ v (aget venom c)) nf ns nv)))
          (recur (inc c) nh np f t sh v nf ns nv))
        (let [avg (fn [x k] (if (pos? k) (/ (Math/round (* 1000.0 (/ x k))) 1000.0) 0.0))]
          [tick nh np (avg f nh) (avg t nh) (avg sh np) (avg v np) nf ns nv])))))

(defn living-births
  "The births that have a living cell (of two particles or more) now: a
  whole cluster, or one cell of a colony."
  [{:keys [n ^ints parent ^ints born ^ints kind]}]
  (let [n (long n)
        roots (if kind (cell-roots n parent kind) (cluster-roots n parent))
        sizes (int-array n)]
    (dotimes [i n] (let [q (aget roots i)] (aset sizes q (inc (aget sizes q)))))
    (into #{} (keep (fn [i] (when (and (== (aget roots i) i) (>= (aget sizes i) 2)
                                       (>= (aget born i) 0))
                              (aget born i))))
          (range n))))

(defn- cluster-sizes
  "For each particle, how many particles its cluster has."
  [n ^ints parent]
  (let [root (int-array n -1)
        size (int-array n)]
    (dotimes [i n]
      (when (neg? (aget root i))
        ;; climb to the root, then mark the way back down
        (let [path (loop [q i path []]
                     (let [p (aget parent q)]
                       (if (or (neg? p) (>= (aget root q) 0))
                         (conj path q)
                         (recur p (conj path q)))))
              top  (peek path)
              r    (if (>= (aget root top) 0) (aget root top) top)]
          (doseq [q path] (aset root (int q) (int r))))))
    (dotimes [i n] (aset size (aget root i) (inc (aget size (aget root i)))))
    (let [out (int-array n)]
      (dotimes [i n] (aset out i (aget size (aget root i))))
      out)))

(defn- kernel
  "Particle-life force at distance r for attraction a: a push closer
  than r-min, then a tent of height a out to r-max."
  [r a r-min r-max]
  (if (< r r-min)
    (- (/ r r-min) 1.0)
    (* a (- 1.0 (/ (Math/abs (double (- (* 2 r) r-max r-min))) (- r-max r-min))))))

(defn- pull-and-push!
  "Step 1 of `step`: every particle pulls and pushes its neighbours (into
  `vx`, `vy`), offers to bond with the ones it touches, and notes which
  touching pairs could react and which kinds are near each particle.
  Its own function so the JVM will compile it: one huge method never is."
  [{:keys [n ^doubles x0 ^doubles y0 ^ints kind ^ints cells gx gy
           ^ints parent ^ints nkids ^ints heads ^ints nxt hw hh
           w h rmax2 r-min r-max span
           ^doubles m f nk touch2 fuse
           ^doubles vx ^doubles vy ^ints near-kinds ^ints rx offers touches
           ^doubles heat melt ^ints roots kin]}]
  (let [n (long n) gx (long gx) gy (long gy) nk (long nk)
        hw (double hw) hh (double hh) w (double w) h (double h)
        rmax2 (double rmax2) r-min (double r-min) r-max (double r-max) span (double span)
        f (double f) touch2 (double touch2) fuse (double fuse) melt (double melt)
        kin (double kin)]
    (dotimes [i n]
      (let [xi (aget x0 i) yi (aget y0 i) ki (long (aget kind i))
            row (* nk ki)
            c  (long (aget cells i))
            ci (rem c gx) cj (quot c gx)
            pi (long (aget parent i))
            hot (aget heat i)
            ;; heat loosens a particle: it's pulled less, and too hot to bond
            pull (/ 1.0 (+ 1.0 (* melt hot)))
            room? (and (< (aget nkids i) (valence ki)) (< hot 1.0))]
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
                                    ;; within a cluster, the bonds and their
                                    ;; angles hold the shape, so the table
                                    ;; pulls (and pushes) only weakly there
                                    a0 a
                                    a (if (== (aget roots i) (aget roots j)) (* a kin) a)
                                    a (if (pos? a) (* a pull) a)
                                    kern (if (< r r-min)
                                           (- (/ r r-min) 1.0)
                                           (* a (- 1.0 (/ (Math/abs (- (* 2.0 r) r-max r-min)) span))))
                                    k (/ (* f kern) r)]
                                (aset vx i (+ (aget vx i) (* k dx)))
                                (aset vy i (+ (aget vy i) (* k dy)))
                                (aset near-kinds i (int (bit-or (aget near-kinds i) (bit-shift-left 1 (aget kind j)))))
                                ;; each way round: [a b] reacts when an a touches a b
                                (when (and (< r2 touch2)
                                           (>= (aget rx (+ (aget kind j) row)) 0))
                                  (vswap! touches conj [i j]))
                                ;; touching, drawn together, and I have room:
                                ;; offer to take j as my child
                                (when (and room? (< r2 touch2) (> a0 fuse) (< (aget heat j) 1.0)
                                           (neg? (aget parent j)))
                                  (vswap! offers conj [i j]))))))
                        (recur (long (aget nxt j)))))))))))))))

(defn- react!
  "Step 2b of `step`: touching pairs react, by the soup's reaction table."
  [{:keys [r R reactions ^ints kind ^doubles heat ^doubles strain ^ints near-kinds ^ints rx
           nk used forms events ripples trim! unbond! ^doubles x0 ^doubles y0
           ^doubles vx ^doubles vy ^ints cells gx gy ^ints heads ^ints nxt
           hw hh w h touches]}]
  (doseq [[i j] touches]
      (when-not (or (@used i) (@used j))
        (let [ri (aget rx (+ (aget kind j) (* nk (aget kind i))))]
          (when (>= ri 0)
            (let [{:keys [near makes burst snap]} (nth reactions ri)
                  ck (when near (kind-index near))
                  chance (* (:rate R)
                            (+ 1.0 (* (:hot-rate R) (+ (aget heat i) (aget heat j))))
                            (* 0.5 (+ (aget strain i) (aget strain j)))
                            0.05)]
              (when (and (or (nil? ck) (not (zero? (bit-and (aget near-kinds i) (bit-shift-left 1 ck)))))
                         (< (r) chance))
                (vswap! used conj i j)
                (let [[ma mb] makes
                      ka (or (kind-index ma) (aget kind i))
                      kb (or (kind-index mb) (aget kind j))
                      ;; how much energy this one gives: mostly about the
                      ;; table's figure, now and then a lot more (a power
                      ;; law, scaled so the average stays put), rarely a
                      ;; real cracker, and more where it's already hot, so
                      ;; cascades build
                      tail (double (:tail R 3.0))
                      spread (/ (Math/pow (- 1.0 (* 0.999 (r))) (/ -1.0 tail))
                                (/ tail (- tail 1.0)))
                      cracker? (< (r) (double (:crackers R 0.0)))
                      burst (min 16.0
                                 (* (double (or burst 1.0))
                                    (min 4.0 spread)
                                    (if cracker? (* (double (:cracker R 10.0)) (+ 0.7 (* 0.6 (r)))) 1.0)
                                    (+ 1.0 (* 0.25 (min 4.0 (+ (aget heat i) (aget heat j)))))))
                      cx (aget x0 i) cy (aget y0 i)]
                  (when (not= ka (aget kind i))
                    (aset kind i (int ka))
                    (vswap! forms update i retype ka r)
                    (trim! i))
                  (when (not= kb (aget kind j))
                    (aset kind j (int kb))
                    (vswap! forms update j retype kb r)
                    (trim! j))
                  (when snap (unbond! i) (unbond! j))
                  (vswap! events conj [cx cy burst])
                  ;; the burst: shove everything near outward, and heat it.
                  ;; A big one reaches further (as far as the next grid
                  ;; cell) and snaps the bonds close to it
                  (let [reach (min (/ (double w) (double gx))
                                   (* (double (:reach R)) (Math/sqrt (max 1.0 burst))))
                        crack? (>= burst (double (:crack R 1e9)))
                        c (long (aget cells i))
                        ci (rem c gx) cj (quot c gx)]
                    (dotimes [dj 3]
                      (dotimes [di 3]
                        (let [ccx (mod (+ ci di -1) gx) ccy (mod (+ cj dj -1) gy)]
                          (loop [q (long (aget heads (+ ccx (* gx ccy))))]
                            (when (>= q 0)
                              (let [dx (- (aget x0 q) cx)
                                    dx (if (> dx hw) (- dx w) (if (< dx (- hw)) (+ dx w) dx))
                                    dy (- (aget y0 q) cy)
                                    dy (if (> dy hh) (- dy h) (if (< dy (- hh)) (+ dy h) dy))
                                    d  (Math/sqrt (+ (* dx dx) (* dy dy)))]
                                (when (< d reach)
                                  (let [fall (- 1.0 (/ d reach))
                                        k (/ (* (:push R) burst fall) (max d 2.0))]
                                    (aset vx q (+ (aget vx q) (* k dx)))
                                    (aset vy q (+ (aget vy q) (* k dy)))
                                    (aset heat q (+ (aget heat q) (* (:heat R) burst fall)))
                                    (when (and crack? (< d (* 0.6 reach)))
                                      (unbond! q)))))
                              (recur (long (aget nxt q)))))))))
                  ;; and a ring of shoves into the water: a ripple
                  (let [ring (* 10.0 (Math/sqrt (max 1.0 burst)))
                        rp (* (double (:ripple R)) (Math/pow burst 0.8))]
                    (dotimes [k 8]
                      (let [a (* k (/ tau 8))
                            ux (Math/cos a) uy (Math/sin a)]
                        (vswap! ripples conj [(+ cx (* ring ux)) (+ cy (* ring uy)) (* rp ux) (* rp uy)]))))))))))))

(defn step
  "The soup one tick later."
  [{:keys [n ^ints kind children fluid tick] :as world}]
  (let [rules (:rules world)
        {:keys [strength force friction max-speed]} (:forces rules)
        {:keys [touch fuse length spring snap decay]} (:bonds rules)
        give  (double (get-in rules [:bonds :give] 0.0))
        damp  (double (get-in rules [:bonds :damp] 0.0))
        ;; the springiness slider softens every bond; each bond's own
        ;; stiffness (its child's :stiff) scales it again
        spring (* (double spring) (- 1.0 (* 0.9 give)))
        link-kind (long (kind-index 'link))
        link-length (double (get-in rules [:links :length] 38))
        link-spring (double (get-in rules [:links :spring] 0.3))
        link-snap (double (get-in rules [:links :snap] 2.4))
        link-decay (double (get-in rules [:links :decay] 1.0))
        ^doubles stiff (or (:stiff world) (double-array n 0.5))
        heat-k (double (get-in rules [:forces :heat] 0.0))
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
        ^doubles v0x (:vx world) ^doubles v0y (:vy world)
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
        offers (volatile! [])
        ;; reactions: who's touching whom, and which kinds are near each
        ^ints rx (reaction-index (:reactions rules))
        ^ints near-kinds (int-array n)
        touches (volatile! [])]
    ;; 1. pull and push between neighbours
    (pull-and-push! {:n n :x0 x0 :y0 y0 :kind kind :cells cells :gx gx :gy gy
                     :parent parent :nkids nkids :heads heads :nxt nxt :hw hw :hh hh
                     :w w :h h :rmax2 rmax2 :r-min r-min :r-max r-max :span span
                     :m m :f f :nk nk :touch2 touch2 :fuse fuse
                     :vx vx :vy vy :near-kinds near-kinds :rx rx :offers offers :touches touches
                     :heat (:heat world) :melt (get-in rules [:react :melt] 0.0)
                     :roots (cluster-roots n parent) :kin (get-in rules [:bonds :kin] 1.0)})
    ;; 2. bonds: springs, and bonds that are new or that snap. A big
    ;; cluster strains: its bonds let go more often, and its particles
    ;; react more readily
    (let [R (:react rules)
          ;; (by cell, so a colony of small cells isn't strained like
          ;; one big clump)
          ^doubles strain (let [cells (cell-roots n parent kind)
                                 counts (int-array n)
                                 _ (dotimes [i n] (let [c (aget cells i)] (aset counts c (inc (aget counts c)))))
                                 sizes (int-array n)
                                 _ (dotimes [i n] (aset sizes i (aget counts (aget cells i))))
                                 k (double (:unstable R))
                                 s0 (double (:strain R))
                                 a (double-array n)]
                            (dotimes [i n]
                              (let [q (/ (aget ^ints sizes i) s0)]
                                (aset a i (+ 1.0 (* k q q)))))
                            a)
          children (volatile! children)
          formed (volatile! 0)
          broken (volatile! 0)
          ^doubles heat (let [a (aclone ^doubles (:heat world))
                                cool (double (:cool R))]
                            (dotimes [i n] (aset a i (* cool (aget a i))))
                            a)
            reactions (:reactions rules)
            ^ints kind (aclone kind)
            forms   (volatile! (:forms world))
            events  (volatile! [])
            ripples (volatile! [])
            used    (volatile! #{})
            ;; a reaction lets go of a particle's bonds, but not of
            ;; tethers: a link holds its cells through a reaction
            unbond! (fn [q]
                      (let [p (aget parent q)]
                        (when (and (>= p 0) (not= (aget kind p) link-kind))
                          (aset parent q -1)
                          (vswap! children update p (fn [cs] (filterv #(not= q %) cs)))
                          (vswap! broken inc)))
                      (when-not (== (aget kind q) link-kind)
                        (doseq [c (nth @children q)]
                          (aset parent (int c) -1)
                          (vswap! broken inc))
                        (vswap! children assoc q [])))
            ;; a particle whose new kind holds fewer children lets the rest go
            trim!   (fn [q]
                      (let [cs (nth @children q) v (valence (aget kind q))]
                        (when (> (count cs) v)
                          (doseq [c (drop v cs)]
                            (aset parent (int c) -1)
                            (vswap! broken inc))
                          (vswap! children assoc q (vec (take v cs))))))]
      ;; new bonds, in order; skip any that would close a loop, or join
      ;; a cell that's dividing to the copy it's making
      (let [apart (into #{} (mapcat (fn [[c job]]
                                      (when-let [ch (first (:got job))]
                                        (let [a (root-of {:parent parent} c)
                                              b (root-of {:parent parent} ch)]
                                          [[a b] [b a]]))))
                        (:jobs world))]
      (doseq [[i j] @offers]
        (when (and (neg? (aget parent j))
                   (< (count (nth @children i)) (valence (aget kind i)))
                   (let [ri (root-of {:parent parent} i)]
                     (and (not= j ri) (not (contains? apart [ri j])))))
          (aset parent (int j) (int i))
          (vswap! children update i conj j)
          (vswap! formed inc))))
      ;; springs
      (dotimes [j n]
        (let [i (aget parent j)]
          (when (>= i 0)
            (let [dx (- (aget x0 j) (aget x0 i))
                  dx (cond (> dx hw) (- dx w) (< dx (- hw)) (+ dx w) :else dx)
                  dy (- (aget y0 j) (aget y0 i))
                  dy (cond (> dy hh) (- dy h) (< dy (- hh)) (+ dy h) :else dy)
                  d  (max 1e-6 (Math/sqrt (+ (* dx dx) (* dy dy))))
                  st (aget stiff j)
                  ;; a link holds its cells on long soft tethers
                  tether? (== (aget kind i) link-kind)
                  rest-l (if tether? link-length (double length))
                  limit (if tether?
                          (* link-snap link-length)
                          ;; a floppy bond stretches further before it snaps
                          (* snap length (+ 1.0 (* 0.8 (- 1.0 st)))))]
              (if (or (> d limit) (< (r) (* decay (if tether? link-decay (aget strain j)) (+ 1.0 (* 4.0 (aget heat j))))))
                (do (aset parent j -1)
                    (vswap! children update i (fn [cs] (filterv #(not= j %) cs)))
                    (vswap! broken inc))
                (let [ux (/ dx d) uy (/ dy d)
                      ;; how fast the bond is stretching (last tick's speeds)
                      sv (+ (* ux (- (aget v0x j) (aget v0x i)))
                            (* uy (- (aget v0y j) (aget v0y i))))
                      ;; a tether only pulls: slack, it's a loose rope and
                      ;; does nothing; taut, it's as strong as ever
                      k (if (and tether? (< d rest-l))
                          0.0
                          (+ (* spring (if tether? link-spring 1.0) (+ 0.15 (* 0.85 st)) (- d rest-l)) (* damp sv)))]
                  (aset vx j (- (aget vx j) (* k ux)))
                  (aset vy j (- (aget vy j) (* k uy)))
                  (aset vx i (+ (aget vx i) (* k ux)))
                  (aset vy i (+ (aget vy i) (* k uy)))))))))
      ;; angles
      (bend! {:n n :x0 x0 :y0 y0 :vx vx :vy vy :parent parent :children @children
              :bends (or (:bend world) (double-array n Math/PI))
              :k (get-in rules [:bonds :bend] 0.0) :w w :h h :kind kind})
      ;; 2b. reactions between touching particles
      (react! {:r r :R R :reactions reactions :kind kind :heat heat :strain strain
               :near-kinds near-kinds :rx rx :nk nk :used used :forms forms :events events
               :ripples ripples :trim! trim! :unbond! unbond! :x0 x0 :y0 y0 :vx vx :vy vy
               :cells cells :gx gx :gy gy :heads heads :nxt nxt :hw hw :hh hh :w w :h h
               :touches @touches})
      ;; 3. every cluster runs its code
      (let [C       (:code rules)
            ^doubles energy (aclone ^doubles (:energy world))
            ^doubles glow   (let [g (aclone ^doubles (:glow world))]
                              (dotimes [i n] (aset g i (* 0.9 (aget g i))))
                              g)
            ^doubles heading (aclone ^doubles (:heading world))
            patches (light-patches world)
            lights  (volatile! {})
            light   (fn [i] (or (get @lights i)
                                (let [l (light-at world patches (aget x0 i) (aget y0 i))]
                                  (vswap! lights assoc i l)
                                  l)))
            senses  (fn [what i]
                      (case what
                        :near (loop [j (aget heads (aget cells i)) k 0]
                                (if (>= j 0) (recur (aget nxt j) (inc k)) (dec k)))
                        :flow (let [[u v] (fluid/sample fluid (aget x0 i) (aget y0 i))]
                                (min 9.0 (* 6 (Math/sqrt (+ (* u u) (* v v))))))
                        :rnd  (* 9 (r))))
            swirls  (volatile! [])
            acts    (volatile! {})
            copiers (volatile! #{})
            biters  (volatile! #{})
            copying (volatile! nil)
            ^ints lin (aclone ^ints (:lin world))
            ^ints gen (aclone ^ints (:gen world))
            ^ints born (aclone ^ints (:born world))
            ^doubles stiff-out (aclone stiff)
            ^doubles bend-out (aclone ^doubles (or ^doubles (:bend world) ^doubles (double-array n Math/PI)))
            ;; the arms-race traits each particle carries, and its cell's
            ^doubles carried (aclone ^doubles (or (:traits world) (double-array (* 4 n))))
            {:keys [cells fang shell venom tough] :as traits} (cell-traits n parent kind carried)
            ctx     {:acts acts :forms @forms :children @children :parent parent
                     :xs x0 :ys y0 :vx vx :vy vy :energy energy :glow glow :heading heading
                     :swirls swirls :light light :senses senses :w w :h h :tick tick :C C
                     :copiers copiers :biters biters :shell shell}]
        (dotimes [i n]
          (when (neg? (aget parent i))
            (run-cluster! ctx i)))
        ;; traits cost upkeep, from every particle that carries them
        (let [up (double (:upkeep C 0.0))]
          (when (pos? up)
            (dotimes [i n]
              (let [t (+ (aget ^doubles fang i) (aget ^doubles shell i) (aget ^doubles venom i) (aget ^doubles tough i))]
                (when (pos? t)
                  (aset energy i (max 0.0 (- (aget energy i) (* up t)))))))))
        ;; energy seeps along bonds
        (let [seep (double (:seep C))]
          (dotimes [j n]
            (let [i (aget parent j)]
              (when (>= i 0)
                (let [d (* seep (- (aget energy i) (aget energy j)))]
                  (aset energy i (- (aget energy i) d))
                  (aset energy j (+ (aget energy j) d)))))))
        ;; 3b. copying
        (vreset! copying
                 (copy! {:r r :C C :tick tick :copiers (sort @copiers) :jobs (:jobs world {})
                         :parent parent :children children :forms forms :kind kind
                         :energy energy :x0 x0 :y0 y0 :vx vx :vy vy :stiff stiff-out
                         :lin lin :gen gen :born born :births (:births world {}) :bends bend-out
                         :next-birth (:next-birth world 0) :next-lin (:next-lin world 1)
                         :copies (:copies world 0) :divisions (:divisions world [])
                         :traits traits :carried carried
                         :touch2 touch2 :w w :h h :gx gx :gy gy :cells cells :heads heads :nxt nxt
                         :heat heat}))
        ;; 3c. biting
        (let [{:keys [bites bitten grafted cut blocked stung]}
              (bite! {:r r :C C :tick tick :biters (sort @biters) :jobs (:jobs @copying) :traits traits :carried carried
                      :parent parent :children children :forms forms :kind kind
                      :energy energy :heat heat :x0 x0 :y0 y0 :vx vx :vy vy :w w :h h
                      :lin lin :gen gen :born born :gx gx :gy gy :heads heads :nxt nxt})]
          (vswap! copying assoc
                  :bites (let [old (:bites world [])] (if (empty? bites) old (vec (take-last 32 (into old bites)))))
                  :bitten (+ (:bitten world 0) bitten)
                  :grafted (+ (:grafted world 0) grafted)
                  :cut (+ (:cut world 0) cut)
                  :blocked (+ (:blocked world 0) blocked)
                  :stung (+ (:stung world 0) stung)))
        ;; 3d. a person's taps send rings through the soup
        (vswap! copying assoc
                :waves (push-waves! (:waves world []) (:inputs world) n x0 y0 vx vy w h)
                :inputs [])
      ;; 4. move: friction, more drag across a bond than along it, a speed
      ;; limit, and the water carries them
      (let [^doubles xs (double-array n)
            ^doubles ys (double-array n)
            across (double (:across C))
            kids @children
            pushes (volatile! [])]
        (dotimes [i n]
          (let [jig (+ heat-k (* (:jostle R) (aget heat i)))
                ux (+ (* friction (aget vx i)) (* jig (- (r) 0.5)))
                uy (+ (* friction (aget vy i)) (* jig (- (r) 0.5)))
                ;; bonded: lose more of the sideways part of the velocity
                [ux uy] (if (or (>= (aget parent i) 0) (seq (nth kids i)))
                          (let [[ax ay] (facing x0 y0 parent kids heading w h i)
                                along (+ (* ux ax) (* uy ay))
                                sx (- ux (* along ax)) sy (- uy (* along ay))]
                            [(- ux (* across sx)) (- uy (* across sy))])
                          [ux uy])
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
        (merge
         (assoc world
               :tick (inc tick)
               :x xs :y ys :vx vx :vy vy
               :energy energy :glow glow :heading heading
               :heat heat :kind kind :forms @forms
               :reacted (+ (:reacted world 0) (count @events))
               ;; the last few reactions, for the sparks and the sound
               :events (let [old (:events world)
                             new (mapv (fn [[x y b]] [tick x y b]) @events)]
                         (if (empty? new) old (vec (take-last 64 (into old new)))))
               :acts @acts
               :parent parent
               :children @children
               :matrix m
               :formed (+ (:formed world) @formed)
               :broken (+ (:broken world) @broken)
               :fluid (fluid/step fluid tick
                                  (-> @pushes (into @ripples)
                                      (into (keep (fn [[what x y fx fy]] (when (= what :push) [x y fx fy])))
                                            (:inputs world)))
                                  @swirls (:water rules))
               :lin lin :gen gen :born born :stiff stiff-out :bend bend-out
               :traits carried :fang fang :shell shell :venom venom :tough tough
               :race (if (zero? (mod tick 60))
                       (let [old (:race world [])]
                         (conj (if (>= (count old) 600) (subvec old 1) old)
                               (race-sample tick traits kind lin)))
                       (:race world [])))
         @copying))))))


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

(defn lineage
  "What's known of the family of the cluster under `root`: its lineage
  (0 for none), its generation, and its parent's program if it's a copy
  made recently enough to remember."
  [{:keys [^ints lin ^ints gen ^ints born births]} root]
  (let [b (when born (aget born root))]
    {:lineage (if lin (aget lin root) 0)
     :generation (if gen (aget gen root) 0)
     :parent (when (and b (>= b 0)) (:program (get births b)))
     :birth (when (and b (>= b 0) (contains? births b)) b)}))

(defn dividing
  "Cells part way through dividing: for each copy under way that has its
  first part, [copier first-part progress lineage], progress 0-1."
  [{:keys [jobs]}]
  (into [] (keep (fn [[c {:keys [got plan lin]}]]
                   (when-let [ch (first got)]
                     [c ch (/ (count (remove nil? got)) (max 1 (count plan))) lin])))
        jobs))

(defn stats [{:keys [n ^ints parent ^ints lin ^ints gen tick formed broken] :as world}]
  (let [roots (filter #(neg? (aget parent %)) (range n))
        csize (into {} (map (fn [r] [r (count (cluster world r))]) roots))
        sizes (frequencies (vals csize))
        bonded (count (filter #(>= (aget parent %) 0) (range n)))
        families (when lin
                   (frequencies (keep (fn [[r k]] (when (and (>= k 3) (pos? (aget lin r))) (aget lin r)))
                                      csize)))]
    {:tick tick
     :particles n
     :bonds bonded
     :clusters (count roots)
     :loose (get sizes 1 0)
     :biggest (reduce max 0 (keys sizes))
     :formed formed
     :broken broken
     :reacted (:reacted world 0)
     :energy (/ (reduce + (:energy world)) n)
     :acts (select-keys (:acts world) ["swim" "turn" "eat" "glow" "stir" "copy"])
     ;; copying: how many copies so far, how many lineages have living
     ;; clusters of three or more, the biggest of them, and the most
     ;; generations any particle is from its lineage's founder
     :copies (:copies world 0)
     :bitten (:bitten world 0)
     :grafted (:grafted world 0)
     :lineages (count families)
     :top-lineages (vec (take 5 (sort-by (comp - val) families)))
     :max-gen (if gen (reduce max 0 (seq gen)) 0)}))
