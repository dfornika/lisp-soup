(ns dfornika.lisp-soup.rng
  "Seeded randomness that gives the same numbers on the JVM and in the
  browser, so a soup can be replayed from its seed anywhere.

  It's counter based: a random number is a hash of some integers (a seed,
  a tick, a creature id, a salt). Nothing is threaded through the
  simulation. Where a function needs a run of numbers, `stream` gives a
  local generator whose numbers depend only on the keys it was made with.")

;; Everything works on unsigned 32-bit integers. The JVM keeps them in
;; longs and masks; JS keeps them in doubles and uses Math.imul and >>>.

(defn u32 [x]
  #?(:clj  (bit-and (long x) 0xFFFFFFFF)
     :cljs (unsigned-bit-shift-right x 0)))

(defn- mul32 [a b]
  #?(:clj  (bit-and (unchecked-multiply (long a) (long b)) 0xFFFFFFFF)
     :cljs (unsigned-bit-shift-right (Math/imul a b) 0)))

(defn- xor [a b]
  #?(:clj  (bit-xor (long a) (long b))
     :cljs (unsigned-bit-shift-right (bit-xor a b) 0)))

(defn- shr [a n]
  (unsigned-bit-shift-right a n))

(defn- add [a b]
  (u32 (+ a b)))

(defn hash32
  "A good 32-bit integer mixer (Chris Wellons' lowbias32)."
  [x]
  (let [x (u32 x)
        x (xor x (shr x 16))
        x (mul32 x 0x7feb352d)
        x (xor x (shr x 15))
        x (mul32 x 0x846ca68b)
        x (xor x (shr x 16))]
    x))

(defn mix
  "Fold integer keys into one 32-bit hash. Keys should be whole numbers."
  ([k] (hash32 (add (u32 k) 0x9e3779b9)))
  ([h k] (hash32 (xor (u32 h) (add (mul32 (u32 k) 0x85ebca6b) 0x9e3779b9))))
  ([h k & ks] (reduce mix (mix h k) ks)))

(defn unit
  "A number in [0, 1) from a 32-bit hash."
  [h]
  (/ (double h) 4294967296.0))

(defn uniform
  "A number in [0, 1) for these keys."
  [& ks]
  (unit (reduce mix 0x2545f491 ks)))

(defn stream
  "A generator of numbers in [0, 1). Each call gives the next one. The
  numbers depend only on `ks`, so using it inside a pure function keeps
  that function pure."
  [& ks]
  (let [base (reduce mix 0x2545f491 ks)
        n    (volatile! 0)]
    (fn [] (unit (mix base (vswap! n inc))))))

(defn chance? [r p] (< (r) p))

(defn pick
  "A random element of a non-empty collection."
  [r coll]
  (let [v (vec coll)]
    (nth v (min (dec (count v)) (int (Math/floor (* (r) (count v))))))))

(defn between [r lo hi]
  (+ lo (* (r) (- hi lo))))

(defn int-between
  "A whole number from lo to hi, both included."
  [r lo hi]
  (+ lo (min (- hi lo) (int (Math/floor (* (r) (inc (- hi lo))))))))
