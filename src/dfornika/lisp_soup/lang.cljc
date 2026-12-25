(ns dfornika.lisp-soup.lang
  "The little Lisp the creatures are written in: its instructions, an
  interpreter with a step budget, and helpers for walking program trees.

  A program is plain Clojure data: nested lists of symbols and small whole
  numbers. Metadata on a list (`^{:hue 0.3 :len 20} (eat)`) sets how that
  part of the body looks and moves; the code itself decides what the
  creature does. Running a program never changes the world directly. It
  returns effects (how hard to swim, whether to eat, ...) for the world
  to apply, so it's a pure function of the program and what the creature
  senses."
  (:require [dfornika.lisp-soup.rng :as rng]))

;; ---------------------------------------------------------------------
;; The instruction set

(def ops
  "Every instruction: its kind and how many arguments a freshly made form
  gets (`:args`, a [min max] range). Kinds are :control, :math, :sense
  and :act."
  {'do    {:kind :control :args [1 3] :doc "run each form, give the last"}
   'if    {:kind :control :args [3 3] :doc "(if test then else): test above 0 runs then"}
   'when  {:kind :control :args [2 3] :doc "(when test & forms)"}
   'rep   {:kind :control :args [2 3] :doc "(rep n & forms): run forms n times, at most 4"}
   'link  {:kind :control :args [1 3] :doc "hold whole cells together on long soft tethers, as a colony; runs each like do"}
   '+     {:kind :math :args [2 2]}
   '-     {:kind :math :args [2 2]}
   '*     {:kind :math :args [2 2]}
   'max   {:kind :math :args [2 2]}
   'min   {:kind :math :args [2 2]}
   '<     {:kind :math :args [2 2] :doc "1 if true, 0 if not"}
   '>     {:kind :math :args [2 2] :doc "1 if true, 0 if not"}
   'light  {:kind :sense :args [0 0] :doc "light where it is, 0 to 9"}
   'energy {:kind :sense :args [0 0] :doc "its own energy"}
   'near   {:kind :sense :args [0 0] :doc "how many creatures are close"}
   'flow   {:kind :sense :args [0 0] :doc "how fast the water is moving, 0 to 9"}
   'age    {:kind :sense :args [0 0] :doc "seconds since it was born"}
   'rnd    {:kind :sense :args [0 0] :doc "a random number, 0 to 9"}
   'swim  {:kind :act :args [1 1] :doc "(swim n): push forward, 0 to 9"}
   'turn  {:kind :act :args [1 1] :doc "(turn n): turn, -9 to 9"}
   'eat   {:kind :act :args [0 0] :doc "turn light into energy"}
   'copy  {:kind :act :args [0 0] :doc "copy a bit more of itself; a child is born when the copy is whole"}
   'glow  {:kind :act :args [1 1] :doc "(glow n): shine, 0 to 9"}
   'stir  {:kind :act :args [1 1] :doc "(stir n): spin the water around it, -9 to 9"}
   'share {:kind :act :args [0 0] :doc "pass one of its plasmids (a part's metadata) to a neighbour"}
   'bite  {:kind :act :args [0 0] :doc "bite the nearest creature if it's close: take some of its energy, and maybe a limb"}
   'bud   {:kind :act :args [0 0] :doc "pinch off the limb holding this bud as a new creature"}})

(def op-names (vec (sort-by str (keys ops))))

(defn kind-of [sym] (get-in ops [sym :kind]))

(def senses (vec (filter #(= :sense (kind-of %)) op-names)))

(def meta-keys
  "The metadata a list can carry, and the range each is kept in."
  {:len   [6.0 60.0]
   :curve [-1.0 1.0]
   :stiff [0.0 1.0]
   :hue   [0.0 1.0]
   :width [2.0 14.0]
   :head  [0.0 1.0]     ; 0.5 or more: this list ends in a head
   :angle [-150.0 180.0]    ; the bend, in degrees, where this list joins its parent
   :stay  [0.0 1.0]})       ; on a program's root: how often a daughter stays tethered to it

(defn clamp [x lo hi] (max lo (min hi x)))

(defn clean-meta
  "Only the metadata keys that mean something here, each in range. Drops
  what a reader adds (line numbers and the like)."
  [m]
  (when (map? m)
    (let [kept (reduce-kv (fn [acc k v]
                            (if-let [[lo hi] (get meta-keys k)]
                              (if (number? v)
                                (assoc acc k (if (= k :hue)
                                               (let [h (mod (double v) 1.0)] h)
                                               (clamp (double v) lo hi)))
                                acc)
                              acc))
                          {} m)]
      (when (seq kept) kept))))

(defn form? [x] (seq? x))

(defn make-list
  "A list of `items` with metadata `m` (nil for none)."
  [items m]
  (let [l (apply list items)]
    (if (seq m) (with-meta l m) l)))

;; ---------------------------------------------------------------------
;; The interpreter

(def empty-fx {:thrust 0.0 :turn 0.0 :eat 0 :copy 0 :glow 0.0 :stir 0.0 :share false
               :bite 0 :bud false})

(defn- truthy? [v] (> v 0))

(defn- num* [v] (if (number? v) v 0))

(defn run
  "Run `program` once with `budget` steps. Each list evaluated costs one
  step; when the steps run out, the rest of the program gives 0 and does
  nothing, so long programs only partly run. `sense` maps sense names
  (:light, :energy, ...) to numbers.

  Returns {:fx effects :used steps}. Anything odd that mutation produces
  (an unknown symbol, a missing argument) gives 0 instead of failing."
  [program sense budget]
  (let [steps (volatile! budget)
        fx    (volatile! empty-fx)]
    (letfn [(sensor [sym] (num* (get sense (keyword (name sym)) 0)))
            (ev [f]
              (cond
                (number? f) f
                (symbol? f) (if (= :sense (kind-of f)) (sensor f) 0)
                (and (seq? f) (seq f))
                (if (<= @steps 0)
                  0
                  (do (vswap! steps dec)
                      (call (first f) (rest f))))
                :else 0))
            (ev-all [forms] (reduce (fn [_ f] (ev f)) 0 forms))
            (arg [args i] (num* (ev (nth args i 0))))
            (call [head args]
              (if-not (symbol? head)
                ;; a list in head position: run everything in it
                (ev-all (cons head args))
                (case (name head)
                  ("do" "link") (ev-all args)
                  "if"   (if (truthy? (arg args 0))
                           (ev (nth args 1 0))
                           (ev (nth args 2 0)))
                  "when" (if (truthy? (arg args 0)) (ev-all (rest args)) 0)
                  "rep"  (let [n (clamp (Math/round (double (arg args 0))) 0 4)]
                           (reduce (fn [_ _] (ev-all (rest args))) 0 (range n)))
                  "+"    (clamp (+ (arg args 0) (arg args 1)) -99 99)
                  "-"    (clamp (- (arg args 0) (arg args 1)) -99 99)
                  "*"    (clamp (* (arg args 0) (arg args 1)) -99 99)
                  "max"  (max (arg args 0) (arg args 1))
                  "min"  (min (arg args 0) (arg args 1))
                  "<"    (if (< (arg args 0) (arg args 1)) 1 0)
                  ">"    (if (> (arg args 0) (arg args 1)) 1 0)
                  ("light" "energy" "near" "flow" "age" "rnd") (sensor head)
                  "swim" (let [n (clamp (arg args 0) 0 9)]
                           (vswap! fx update :thrust + n) n)
                  "turn" (let [n (clamp (arg args 0) -9 9)]
                           (vswap! fx update :turn + n) n)
                  "eat"  (do (vswap! fx update :eat inc) (sensor 'light))
                  "copy" (do (vswap! fx update :copy inc) 1)
                  "glow" (let [n (clamp (arg args 0) 0 9)]
                           (vswap! fx update :glow max n) n)
                  "stir" (let [n (clamp (arg args 0) -9 9)]
                           (vswap! fx update :stir + n) n)
                  "share" (do (vswap! fx assoc :share true) (sensor 'near))
                  "bite"  (do (vswap! fx update :bite inc) (sensor 'near))
                  "bud"   (do (vswap! fx assoc :bud true) (sensor 'energy))
                  ;; an unknown instruction still runs what's inside it
                  (ev-all args))))]
      (ev program)
      {:fx @fx :used (- budget @steps)})))

;; ---------------------------------------------------------------------
;; Walking trees

(defn node-count
  "Every list, symbol and number in the program."
  [form]
  (if (form? form) (reduce + 1 (map node-count form)) 1))

(defn list-count [form]
  (if (form? form) (reduce + 1 (map list-count form)) 0))

(defn depth [form]
  (if (form? form) (inc (reduce max 0 (map depth form))) 0))

(defn list-paths
  "Paths (vectors of child positions) to every list, root first, in
  reading order."
  ([form] (list-paths form []))
  ([form path]
   (when (form? form)
     (cons path
           (mapcat (fn [i child] (list-paths child (conj path i)))
                   (range) form)))))

(defn get-at [form path]
  (reduce (fn [f i] (nth f i nil)) form path))

(defn update-at
  "Replace the node at `path` with (f node), keeping each list's metadata."
  [form path f]
  (if (empty? path)
    (f form)
    (let [[i & more] path
          items (vec form)]
      (make-list (assoc items i (update-at (nth items i) more f)) (meta form)))))

;; ---------------------------------------------------------------------
;; A structural hash that's the same on the JVM and in JS (Clojure's own
;; `hash` isn't), ignoring metadata. The body uses it to pick shapes, so
;; the same code always looks the same, wherever it runs.

(defn- str-hash [s]
  (let [s (str s)]
    (loop [i 0 h 0x811c9dc5]
      (if (< i (count s))
        (recur (inc i) (rng/mix h #?(:clj (int (.charAt ^String s i))
                                     :cljs (.charCodeAt s i))))
        h))))

(defn shash [form]
  (cond
    (form? form)   (reduce rng/mix 0x51ed27 (map shash form))
    (symbol? form) (rng/mix 0x5ca1ab1e (str-hash (name form)))
    (number? form) (rng/mix 0x0dd (rng/u32 (Math/floor (* 16 (double form)))))
    :else          0x7))

;; ---------------------------------------------------------------------
;; Printing, as coloured tokens for the inspector

(defn- fmt-num [x]
  (if (and (number? x) (== x (Math/floor x)) (< (Math/abs (double x)) 1e9))
    (str (long x))
    (str (/ (Math/round (* 100.0 (double x))) 100.0))))

(defn- meta-tokens [m]
  (when-let [m (clean-meta m)]
    [[:meta (str "^{"
                 (->> (sort-by key m)
                      (map (fn [[k v]] (str k " " (fmt-num v))))
                      (interpose " ")
                      (apply str))
                 "}")]
     [:space " "]]))

(defn- atom-token [x]
  (cond
    (number? x) [:num (fmt-num x)]
    (symbol? x) [(or (kind-of x) :sym) (str x)]
    :else       [:sym (pr-str x)]))

(defn flat-tokens
  "The form on one line."
  [form]
  (if (form? form)
    (vec (concat (meta-tokens (meta form))
                 [[:paren "("]]
                 (->> form (map flat-tokens) (interpose [[:space " "]]) (apply concat))
                 [[:paren ")"]]))
    [(atom-token form)]))

(defn- width-of [tokens] (reduce + (map (comp count second) tokens)))

(defn- indent [n] (when (pos? n) [[:space (apply str (repeat n " "))]]))

(defn- code-lines* [form width ind]
  (let [flat (flat-tokens form)]
    (if (or (not (form? form))
            (<= (+ ind (width-of flat)) width)
            (empty? form))
      [(vec (concat (indent ind) flat))]
      (let [[head & args] form
            first-line (vec (concat (indent ind)
                                    (meta-tokens (meta form))
                                    [[:paren "("]]
                                    (flat-tokens head)))
            body (vec (mapcat #(code-lines* % width (+ ind 2)) args))]
        (if (empty? body)
          [(conj first-line [:paren ")"])]
          (into [first-line]
                (update body (dec (count body)) conj [:paren ")"])))))))

(defn code-lines
  "The program laid out in lines no wider than `width` where it can be.
  Each line is a vector of [kind text] tokens; kinds are :paren, :meta,
  :num, :sym, :space, and the op kinds :control, :math, :sense, :act."
  ([form] (code-lines form 36))
  ([form width] (code-lines* form width 0)))

(defn program->str
  "The program as text, laid out like the inspector shows it."
  ([form] (program->str form 36))
  ([form width]
   (->> (code-lines form width)
        (map #(apply str (map second %)))
        (interpose "\n")
        (apply str))))
