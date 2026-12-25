(ns dfornika.lisp-soup.world
  "The soup: creatures, light and water, and one tick of their lives.

  The world is a plain map, and `step` is a pure function from one world
  to the next. All randomness comes from the seed (see `rng`), so the same
  seed and rules always give the same soup, on the JVM or in a browser.

  Each tick, every creature senses its surroundings, runs its program
  with a small step budget, and the world applies what the program asked
  for: swimming, turning, eating light, stirring the water, copying
  itself a little further, passing a plasmid on, biting a neighbour,
  budding off a limb as a new creature. Then the water moves,
  the hungry and the old die, and the reaper keeps the soup from
  overfilling."
  (:require [dfornika.lisp-soup.body :as body]
            [dfornika.lisp-soup.fluid :as fluid]
            [dfornika.lisp-soup.lang :as lang]
            [dfornika.lisp-soup.mutate :as mutate]
            [dfornika.lisp-soup.rng :as rng]
            [dfornika.lisp-soup.rules :as rules]
            [dfornika.lisp-soup.seeds :as seeds]))

(def ^:private tau (* 2 Math/PI))

;; salts, so each use of randomness gets its own numbers
(def ^:private salt {:place 1 :rnd 2 :copy 3 :share 4 :age 5 :light 6
                     :fluid 7 :heading 8 :hue 9 :immigrant 10 :seed 11
                     :bite 12 :bud 13})

;; ---------------------------------------------------------------------
;; Space

(defn wrap [x size] (let [m (mod x size)] (if (neg? m) (+ m size) m)))

(defn delta
  "The shortest way from a to b on a ring of `size`."
  [a b size]
  (let [d (- b a)
        h (/ size 2)]
    (cond (> d h)     (- d size)
          (< d (- h)) (+ d size)
          :else       d)))

(defn distance [w ax ay bx by]
  (Math/hypot (delta ax bx (:w w)) (delta ay by (:h w))))

;; ---------------------------------------------------------------------
;; Light: a few soft bright patches drifting slowly through the soup

(defn light-patches
  "Where the light patches are at the world's current tick: [{:x :y :r :s}]."
  [{:keys [w h seed tick] :as world}]
  (let [n (get-in world [:rules :light :patches])]
    (vec (for [i (range n)]
           (let [r  (rng/stream seed (:light salt) i)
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
  ([world x y] (light-at world (light-patches world) x y))
  ([world patches x y]
   (min 1.0
        (reduce (fn [acc {pr :r s :s px :x py :y}]
                  (let [d (distance world x y px py)]
                    (+ acc (* s (Math/exp (- (/ (* d d) (* 2 pr pr))))))))
                (get-in world [:rules :light :base])
                patches))))

;; ---------------------------------------------------------------------
;; Creatures

(defn- with-body [c]
  (let [b (body/layout (:program c) (:hue c))]
    (assoc c
           :body b
           :nodes (lang/node-count (:program c))
           :body-version (inc (or (:body-version c) 0)))))

(defn- max-age [world id]
  (let [{:keys [max-age age-jitter]} (get-in world [:rules :life])]
    (* max-age (+ 1 (* age-jitter (- (* 2 (rng/uniform (:seed world) (:age salt) id)) 1))))))

(defn new-creature
  "A creature with `program`, before it's given an id."
  [{:keys [program hue x y heading energy generation lineage parent name]}]
  (with-body
    {:program    program
     :hue        hue
     :name       name
     :x x :y y :heading heading
     :vx 0.0 :vy 0.0 :spin 0.0
     :energy     energy
     :age        0
     :copied     0.0
     :generation (or generation 0)
     :lineage    lineage
     :parent     parent
     :plasmids   0
     :children   0
     :last-share -100000
     :last-bite  -100000
     :last-bud   -100000
     :bites      0
     :bitten     0
     :buds       0
     :glow       0.0
     :fx         lang/empty-fx}))

(defn- identify
  "Give a new creature its id, birth tick and lifespan."
  [world c id]
  (assoc c :id id :born (:tick world)
         :lineage (or (:lineage c) id)
         :max-age (max-age world id)))

(defn- add-creature [world c]
  (-> world
      (update :creatures conj (identify world c (:next-id world)))
      (update :next-id inc)))

(defn- number-newborn
  "Give ids to the creatures in `cs` that don't have one yet. Returns
  [creatures next-id]."
  [world cs]
  (reduce (fn [[acc next-id] c]
            (if (:id c)
              [(conj acc c) next-id]
              [(conj acc (identify world c next-id)) (inc next-id)]))
          [[] (:next-id world)]
          cs))

(defn- seed-creature
  "A fresh copy of one of the seed creatures, somewhere at random."
  [world r]
  (let [{:keys [program hue name]} (rng/pick r seeds/seeds)]
    (new-creature {:program program
                   :hue     (mod (+ hue (* 0.04 (- (r) 0.5))) 1.0)
                   :name    name
                   :x       (* (r) (:w world))
                   :y       (* (r) (:h world))
                   :heading (* tau (r))
                   :energy  (get-in world [:rules :energy :start])})))

;; ---------------------------------------------------------------------
;; Making a world

(defn create
  "A new soup from `seed`, shaped like a screen `aspect` (width/height)
  wide, with `overrides` merged into the default rules."
  ([seed aspect] (create seed aspect {}))
  ([seed aspect overrides]
   (let [rs   (rules/merge-rules overrides)
         {:keys [area cell population]} (:world rs)
         aspect (max 0.4 (min 2.5 aspect))
         w0   (Math/sqrt (* area aspect))
         nx   (max 8 (long (Math/round (/ w0 cell))))
         ny   (max 8 (long (Math/round (/ (/ w0 aspect) cell))))
         r    (rng/stream seed (:seed salt))
         {:keys [modes current]} (:fluid rs)
         world {:seed seed :tick 0 :rules rs
                :w (* nx cell) :h (* ny cell)
                :fluid (fluid/make nx ny cell (fluid/background-modes r modes current))
                :creatures [] :next-id 1
                :births 0 :deaths 0 :immigrants 0 :shares 0
                :bites 0 :buds 0}]
     (reduce (fn [w _] (add-creature w (seed-creature w r)))
             world (range population)))))

;; ---------------------------------------------------------------------
;; One tick

(defn- neighbours
  "For each creature (by position in the vector): how many are within
  `radius`, and the nearest one within `reach` (its index and distance;
  nil and ##Inf when none is that close). Creatures are sorted into a
  grid of `reach`-sized cells first, so each only looks at its own cell
  and the eight around it."
  [world cs radius reach]
  (let [n  (count cs)
        W  (double (:w world)) H (double (:h world))
        hw (/ W 2) hh (/ H 2)
        gx (max 1 (long (Math/floor (/ W reach))))
        gy (max 1 (long (Math/floor (/ H reach))))
        xs (double-array (map :x cs))
        ys (double-array (map :y cs))
        cx (fn [x] (mod (long (Math/floor (* gx (/ x W)))) gx))
        cy (fn [y] (mod (long (Math/floor (* gy (/ y H)))) gy))
        buckets (reduce (fn [b i] (update b (+ (cx (aget xs i)) (* gx (cy (aget ys i)))) conj i))
                        (vec (repeat (* gx gy) [])) (range n))
        r2 (* radius radius) reach2 (* reach reach)]
    (mapv (fn [i]
            (let [x (aget xs i) y (aget ys i)
                  ci (cx x) cj (cy y)
                  cells (distinct (for [dj [-1 0 1] di [-1 0 1]]
                                    (+ (mod (+ ci di) gx) (* gx (mod (+ cj dj) gy)))))]
              (loop [cells cells cnt 0 best nil bd2 ##Inf]
                (if-let [k (first cells)]
                  (let [b (nth buckets k) m (count b)
                        [cnt best bd2]
                        (loop [q 0 cnt cnt best best bd2 bd2]
                          (if (< q m)
                            (let [j (nth b q)]
                              (if (== i j)
                                (recur (inc q) cnt best bd2)
                                (let [dx (- (aget xs j) x)
                                      dx (cond (> dx hw) (- dx W) (< dx (- hw)) (+ dx W) :else dx)
                                      dy (- (aget ys j) y)
                                      dy (cond (> dy hh) (- dy H) (< dy (- hh)) (+ dy H) :else dy)
                                      d2 (+ (* dx dx) (* dy dy))
                                      closer? (and (< d2 reach2) (< d2 bd2))]
                                  (recur (inc q)
                                         (if (< d2 r2) (inc cnt) cnt)
                                         (if closer? j best)
                                         (if closer? d2 bd2)))))
                            [cnt best bd2]))]
                    (recur (rest cells) cnt best bd2))
                  {:near cnt :nearest best :nearest-d (Math/sqrt bd2)}))))
          (range n))))

(defn- live
  "Run one creature's program and apply what it asked for to itself.
  Returns the creature with :push, :swirl and :share-to set for the
  world to deal with."
  [world patches {:keys [near nearest nearest-d]} cs c]
  (let [rs (:rules world)
        {:keys [x y id]} c
        light  (light-at world patches x y)
        [fu fv] (fluid/sample (:fluid world) x y)
        flow   (Math/hypot fu fv)
        sense  {:light  (* 9 light)
                :energy (:energy c)
                :near   near
                :flow   (min 9.0 (* 6 flow))
                :age    (/ (:age c) 60.0)
                :rnd    (* 9 (rng/uniform (:seed world) (:rnd salt) (:tick world) id))}
        {:keys [fx]} (lang/run (:program c) sense (get-in rs [:run :budget]))
        E      (:energy rs)
        M      (:motion rs)
        stiff  (get-in c [:body :stiff])
        ;; energy in and out
        eats   (min (:eat fx) (:eat-cap E))
        thrust (min 9.0 (:thrust fx))
        stir   (:stir fx)
        energy (-> (:energy c)
                   (- (:base E) (* (:per-node E) (:nodes c)))
                   (+ (* (:eat E) light eats))
                   (- (* (:swim E) thrust) (* (:stir E) (Math/abs (double stir))) (* (:glow E) (:glow fx))))
        ;; copying
        C      (:copy rs)
        copies (min (:copy fx) (:max-per-tick C))
        can-copy? (> energy (:min-energy C))
        dcopy  (if can-copy? (* (:speed C) copies) 0.0)
        energy (- energy (* dcopy (:per-node C)))
        ;; moving: stiff bodies swim better, floppy ones drift with the water
        heading (+ (:heading c) (:spin c))
        spin   (+ (* (:spin c) (:spin-drag M)) (* (:turn M) (:turn fx)))
        push   (* (:swim M) thrust (+ 0.5 (* 0.5 stiff)))
        ax     (* push (Math/cos heading))
        ay     (* push (Math/sin heading))
        vx     (+ (* (:drag M) (:vx c)) ax)
        vy     (+ (* (:drag M) (:vy c)) ay)
        sp     (Math/hypot vx vy)
        k      (if (> sp (:max-speed M)) (/ (:max-speed M) sp) 1.0)
        vx     (* k vx) vy (* k vy)
        carry  (- 1.2 (* 0.6 stiff))
        S      (:share rs)
        share? (and (:share fx)
                    nearest
                    (< nearest-d (:range S))
                    (> (- (:tick world) (:last-share c)) (:cooldown S))
                    (> energy (* 2 (:share E))))
        B      (:bite rs)
        bite?  (and (pos? (:bite fx))
                    nearest
                    (< nearest-d (:range B))
                    ;; kin don't bite kin
                    (not= (:lineage c) (:lineage (nth cs nearest)))
                    (> (- (:tick world) (:last-bite c)) (:cooldown B))
                    (> energy (:cost B)))
        energy (if bite? (- energy (:cost B)) energy)
        D      (:bud rs)
        bud?   (and (:bud fx)
                    (> (- (:tick world) (:last-bud c)) (:cooldown D))
                    (> energy (:min-energy D)))]
    (assoc c
           :x (wrap (+ x vx (* carry fu)) (:w world))
           :y (wrap (+ y vy (* carry fv)) (:h world))
           :vx vx :vy vy
           :heading (wrap heading tau)
           :spin spin
           :energy (min (:cap E) (if share? (- energy (:share E)) energy))
           :copied (+ (:copied c) dcopy)
           :age (inc (:age c))
           :glow (:glow fx)
           :light light
           :fx fx
           :last-share (if share? (:tick world) (:last-share c))
           :share-to (when share? (:id (nth cs nearest)))
           :bite-to (when bite? (:id (nth cs nearest)))
           :last-bite (if bite? (:tick world) (:last-bite c))
           :bud? bud?
           :push (when (pos? thrust)
                   [x y (* -1 (:push-back M) ax) (* -1 (:push-back M) ay)])
           :swirl (when-not (zero? stir) [x y (* (:stir M) stir)]))))

(defn- give-birth
  "If `c` has finished copying itself, the parent (with half its energy
  left) and its child; otherwise just `c`."
  [world c]
  (if (< (:copied c) (:nodes c))
    [c]
    (let [r      (rng/stream (:seed world) (:copy salt) (:tick world) (:id c))
          prog   (mutate/copy-program (:program c) r (get-in world [:rules :mutation]))
          half   (/ (:energy c) 2)
          back   (+ (:heading c) Math/PI (* 0.8 (- (r) 0.5)))
          dist   (* 0.6 (get-in c [:body :radius]))
          child  (new-creature
                  {:program    prog
                   :hue        (mod (+ (:hue c) (* 0.03 (- (r) 0.5))) 1.0)
                   :name       (:name c)
                   :x          (wrap (+ (:x c) (* dist (Math/cos back))) (:w world))
                   :y          (wrap (+ (:y c) (* dist (Math/sin back))) (:h world))
                   :heading    (wrap (+ (:heading c) (* 1.2 (- (r) 0.5))) tau)
                   :energy     half
                   :generation (inc (:generation c))
                   :lineage    (:lineage c)
                   :parent     (:id c)})]
      [(assoc c :energy half :copied 0.0 :children (inc (:children c)))
       (assoc child :parent-program (:program c))])))

(defn- bud-limb
  "What a bud grows into: the root's instruction with the one limb that
  holds the `bud`, or the whole program when the bud sits right on the
  root (then budding is a quick split in two)."
  [program]
  (let [holds-bud? (fn [f] (some #(= 'bud %) (tree-seq lang/form? seq f)))
        limb (some #(when (and (lang/form? %) (holds-bud? %)) %) (rest program))]
    (if (or (nil? limb) (= 'bud (first limb)))
      program
      (lang/make-list [(first program) limb] (meta program)))))

(defn- bud-off
  "If `c` asked to bud this tick, the parent and its bud; otherwise just
  `c`. The parent keeps all of itself and pays to grow the bud, which
  starts with a share of the parent's energy."
  [world c]
  (if-not (:bud? c)
    [c]
    (let [D     (get-in world [:rules :bud])
          r     (rng/stream (:seed world) (:bud salt) (:tick world) (:id c))
          prog  (mutate/copy-program (bud-limb (:program c)) r (get-in world [:rules :mutation]))
          give  (* (:give D) (:energy c))
          cost  (* (:per-node D) (lang/node-count prog))
          side  (+ (:heading c) (if (< (r) 0.5) 1.6 -1.6) (* 0.6 (- (r) 0.5)))
          dist  (* 0.5 (get-in c [:body :radius]))
          child (new-creature
                 {:program    prog
                  :hue        (mod (+ (:hue c) (* 0.03 (- (r) 0.5))) 1.0)
                  :name       (:name c)
                  :x          (wrap (+ (:x c) (* dist (Math/cos side))) (:w world))
                  :y          (wrap (+ (:y c) (* dist (Math/sin side))) (:h world))
                  :heading    (wrap (+ (:heading c) (* 1.5 (- (r) 0.5))) tau)
                  :energy     give
                  :generation (inc (:generation c))
                  :lineage    (:lineage c)
                  :parent     (:id c)})]
      [(assoc c
              :energy (- (:energy c) give cost)
              :last-bud (:tick world)
              :buds (inc (:buds c))
              :children (inc (:children c)))
       (assoc child :parent-program (:program c) :budded? true)])))

(defn- leaf-limbs
  "Paths to the lists that end a limb: not the root, no lists inside."
  [program]
  (filter (fn [p] (and (seq p)
                       (not-any? lang/form? (lang/get-at program p))))
          (lang/list-paths program)))

(defn- tear-off
  "`program` without the list at `path`."
  [program path]
  (lang/update-at program (pop path)
                  (fn [l]
                    (let [v (vec l) i (peek path)]
                      (lang/make-list (into (subvec v 0 i) (subvec v (inc i))) (meta l))))))

(defn- apply-bites
  "Each biter takes a bite of its nearest neighbour: some of its energy,
  and now and then a limb, which feeds the biter too. Returns
  [creatures bites]."
  [world cs]
  (let [bites (keep (fn [c] (when-let [to (:bite-to c)] [(:id c) to])) cs)]
    (if (empty? bites)
      [cs 0]
      (let [B       (get-in world [:rules :bite])
            cap     (get-in world [:rules :energy :cap])
            by-id   (into {} (map (juxt :id identity)) cs)
            changed (reduce
                     (fn [acc [from to]]
                       (let [biter  (get acc from (get by-id from))
                             victim (get acc to (get by-id to))]
                         (if (or (nil? victim) (<= (:energy victim) 0) (<= (:energy biter) 0))
                           acc
                           (let [r     (rng/stream (:seed world) (:bite salt) (:tick world) from)
                                 take  (min (:amount B) (:energy victim))
                                 limbs (when (rng/chance? r (:limb B))
                                         (seq (leaf-limbs (:program victim))))
                                 path  (when limbs (rng/pick r limbs))
                                 eaten (if path (lang/node-count (lang/get-at (:program victim) path)) 0)
                                 victim (cond-> (-> victim
                                                    (update :energy - take)
                                                    (update :bitten inc))
                                          path (-> (assoc :program (tear-off (:program victim) path))
                                                   with-body))]
                             (assoc acc
                                    to victim
                                    from (-> biter
                                             (update :energy #(min cap (+ % (* (:gain B) take) (* (:per-node B) eaten))))
                                             (update :bites inc)))))))
                     {} bites)]
        [(mapv #(get changed (:id %) %) cs) (count bites)]))))

(defn- dead? [c]
  (or (<= (:energy c) 0) (> (:age c) (:max-age c))))

(defn- reap
  "Keep at most `max-pop`, removing the oldest and hungriest first."
  [cs max-pop cap]
  (if (<= (count cs) max-pop)
    cs
    (let [score (fn [c] (- (/ (:age c) (:max-age c)) (/ (:energy c) cap)))
          doomed (->> cs (sort-by score >) (take (- (count cs) max-pop)) (map :id) set)]
      (filterv #(not (doomed (:id %))) cs))))

(defn- apply-shares
  "Pass plasmids from each sharer to its nearest neighbour."
  [world cs]
  (let [shares (keep (fn [c] (when-let [to (:share-to c)] [c to])) cs)]
    (if (empty? shares)
      [cs 0]
      (let [by-id (into {} (map (juxt :id identity)) cs)
            changed (reduce (fn [acc [donor to]]
                              (let [rcpt (get acc to (get by-id to))
                                    r    (rng/stream (:seed world) (:share salt) (:tick world) (:id donor))]
                                (if-let [{:keys [program]} (and rcpt (mutate/transfer (:program donor) (:program rcpt) r))]
                                  (assoc acc to (-> rcpt
                                                    (assoc :program program)
                                                    (update :plasmids inc)
                                                    with-body))
                                  acc)))
                            {} shares)]
        [(mapv #(get changed (:id %) %) cs) (count changed)]))))

(defn step
  "The world one tick later."
  [world]
  (let [rs      (:rules world)
        cs      (:creatures world)
        patches (light-patches world)
        nbrs    (neighbours world cs (get-in rs [:sense :near])
                            (max (get-in rs [:sense :near]) (get-in rs [:share :range])
                                 (get-in rs [:bite :range])))
        lived   (mapv #(live world patches %1 cs %2) nbrs cs)
        pushes  (keep :push lived)
        swirls  (keep :swirl lived)
        [shared nshares] (apply-shares world lived)
        [bitten nbites] (apply-bites world shared)
        ;; births add to the end, so older creatures keep their order
        [born next-id] (number-newborn
                        world (reduce (fn [acc c]
                                        (let [[p & kids] (give-birth world c)
                                              [p & buds] (bud-off world p)]
                                          (into acc (concat [p] kids buds))))
                                      [] bitten))
        nbuds   (count (filter :budded? born))
        nborn   (- (count born) (count shared))
        alive   (filterv (complement dead?) born)
        ndead   (- (count born) (count alive))
        kept    (reap alive (get-in rs [:world :max-pop]) (get-in rs [:energy :cap]))
        world   (-> world
                    (assoc :creatures (mapv #(dissoc % :push :swirl :share-to :bite-to :bud? :budded?) kept)
                           :next-id next-id)
                    (update :births + nborn)
                    (update :deaths + ndead (- (count alive) (count kept)))
                    (update :shares + nshares)
                    (update :bites + nbites)
                    (update :buds + nbuds)
                    (assoc :fluid (fluid/step (:fluid world) (:tick world) pushes swirls (:fluid rs))))
        ;; keep a few alive: a seed creature drifts in when the soup is nearly empty
        world   (if (< (count (:creatures world)) (get-in rs [:world :min-pop]))
                  (-> world
                      (add-creature (seed-creature world (rng/stream (:seed world) (:immigrant salt) (:tick world))))
                      (update :immigrants inc))
                  world)]
    (update world :tick inc)))

(defn run
  "`n` ticks later."
  [world n]
  (reduce (fn [w _] (step w)) world (range n)))

;; ---------------------------------------------------------------------
;; Looking at it

(defn creature [world id]
  (some #(when (= id (:id %)) %) (:creatures world)))

(defn pick
  "The creature at (x, y), if one is within `slop` of its body."
  [world x y slop]
  (->> (:creatures world)
       (map (fn [c] [c (- (distance world x y (:x c) (:y c))
                          (* 0.7 (get-in c [:body :radius])))]))
       (filter (fn [[_ d]] (< d slop)))
       (sort-by second)
       ffirst))

(defn stats [world]
  (let [cs (:creatures world)]
    {:tick       (:tick world)
     :population (count cs)
     :births     (:births world)
     :deaths     (:deaths world)
     :shares     (:shares world)
     :immigrants (:immigrants world)
     :bites      (:bites world)
     :buds       (:buds world)
     :generation (reduce max 0 (map :generation cs))
     :lineages   (count (distinct (map :lineage cs)))
     :mean-nodes (if (seq cs) (/ (reduce + (map :nodes cs)) (double (count cs))) 0.0)
     :names      (frequencies (map :name cs))}))
