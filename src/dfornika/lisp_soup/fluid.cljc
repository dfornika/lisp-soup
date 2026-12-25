(ns dfornika.lisp-soup.fluid
  "A cheap, coarse water flow for the soup to drift in.

  The water is a low-resolution grid of velocities that wraps at the
  edges like the world does. Each tick: a slow, swirling background
  current pulls the water along, creatures push and stir it, the flow
  carries itself along (advection), smooths out (viscosity), is made
  roughly incompressible (a few Jacobi passes of a pressure solve, as in
  Jos Stam's 'stable fluids'), and loses a little speed.

  `step` copies the arrays it changes, so it's a pure function of the
  flow you give it, even though it uses arrays inside for speed.")

(def ^:private tau (* 2 Math/PI))

(defn- neighbour-index
  "For each cell, the index of the cell `di`, `dj` away, wrapping."
  [nx ny di dj]
  (let [a (int-array (* nx ny))]
    (dotimes [j ny]
      (dotimes [i nx]
        (aset a (+ i (* nx j))
              (int (+ (mod (+ i di nx) nx) (* nx (mod (+ j dj ny) ny)))))))
    a))

(defn make
  "Still water: `nx` by `ny` cells, each `cs` world units wide. `modes`
  are the background current's waves (see `background-modes`)."
  [nx ny cs modes]
  {:nx nx :ny ny :cs cs :modes modes
   :u (double-array (* nx ny))
   :v (double-array (* nx ny))
   ;; neighbour lookups, worked out once
   :west  (neighbour-index nx ny -1 0)
   :east  (neighbour-index nx ny 1 0)
   :north (neighbour-index nx ny 0 -1)
   :south (neighbour-index nx ny 0 1)})

(defn width [f] (* (:nx f) (:cs f)))
(defn height [f] (* (:ny f) (:cs f)))

(defn background-modes
  "A few waves of a stream function, from `r` (an rng stream). Their
  wave numbers are whole, so the current wraps around seamlessly."
  [r n strength]
  (vec (for [_ (range n)]
         {:m     (- (int (Math/floor (* 5 (r)))) 2)
          :n     (- (int (Math/floor (* 5 (r)))) 2)
          :amp   (* strength (+ 0.4 (r)))
          :omega (* 0.0012 (+ 0.3 (r)))
          :phase (* tau (r))})))

(defn background-at
  "The background current at (x, y) at time `t` (in ticks). It comes from
  a stream function, so it has no sources or sinks."
  [f x y t]
  (let [w (width f) h (height f)]
    (reduce (fn [[u v] {:keys [m n amp omega phase]}]
              (let [arg (+ (* tau (+ (/ (* m x) w) (/ (* n y) h))) (* omega t) phase)
                    c   (Math/cos arg)]
                [(+ u (* amp tau (/ n h) c 100))
                 (- v (* amp tau (/ m w) c 100))]))
            [0.0 0.0]
            (:modes f))))

(defn- wrap-i [i n] (let [k (mod i n)] (if (neg? k) (+ k n) k)))

(defn- at [^doubles a nx ny i j]
  (aget a (+ (wrap-i i nx) (* nx (wrap-i j ny)))))

(defn- sample-array
  "Bilinear sample of a cell-centred array at world (x, y), wrapping."
  [^doubles a nx ny cs x y]
  (let [gx (- (/ x cs) 0.5)
        gy (- (/ y cs) 0.5)
        i0 (Math/floor gx)
        j0 (Math/floor gy)
        tx (- gx i0)
        ty (- gy j0)
        i0 (long i0)
        j0 (long j0)]
    (+ (* (- 1 tx) (- 1 ty) (at a nx ny i0 j0))
       (* tx (- 1 ty) (at a nx ny (inc i0) j0))
       (* (- 1 tx) ty (at a nx ny i0 (inc j0)))
       (* tx ty (at a nx ny (inc i0) (inc j0))))))

(defn sample
  "The water's velocity at world (x, y), as [vx vy] in world units per
  tick."
  [{:keys [nx ny cs u v]} x y]
  [(sample-array u nx ny cs x y)
   (sample-array v nx ny cs x y)])

(defn- splat!
  "Add (fx, fy) at world (x, y), shared bilinearly over four cells."
  [^doubles u ^doubles v nx ny cs x y fx fy]
  (let [gx (- (/ x cs) 0.5)
        gy (- (/ y cs) 0.5)
        i0 (Math/floor gx)
        j0 (Math/floor gy)
        tx (- gx i0)
        ty (- gy j0)
        i0 (long i0)
        j0 (long j0)]
    (doseq [[di dj w] [[0 0 (* (- 1 tx) (- 1 ty))] [1 0 (* tx (- 1 ty))]
                       [0 1 (* (- 1 tx) ty)] [1 1 (* tx ty)]]]
      (let [k (+ (wrap-i (+ i0 di) nx) (* nx (wrap-i (+ j0 dj) ny)))]
        (aset u k (+ (aget u k) (* w fx)))
        (aset v k (+ (aget v k) (* w fy)))))))

(defn- spin!
  "Swirl the water around world (x, y): `s` above 0 is clockwise on
  screen. Reaches about two cells out."
  [^doubles u ^doubles v nx ny cs x y s]
  (let [ci (long (Math/floor (/ x cs)))
        cj (long (Math/floor (/ y cs)))]
    (doseq [di (range -2 3) dj (range -2 3)]
      (let [i  (+ ci di) j (+ cj dj)
            dx (- (* (+ i 0.5) cs) x)
            dy (- (* (+ j 0.5) cs) y)
            d  (max 1.0 (Math/hypot dx dy))
            fall (Math/exp (- (/ (* d d) (* 2.0 cs cs))))
            k  (+ (wrap-i i nx) (* nx (wrap-i j ny)))]
        (aset u k (+ (aget u k) (* s fall (/ (- dy) d))))
        (aset v k (+ (aget v k) (* s fall (/ dx d))))))))

(defn- background-into!
  "Fill `bu`, `bv` with the background current at each cell centre."
  [{:keys [nx ny cs modes] :as f} t ^doubles bu ^doubles bv]
  (let [w (double (width f)) h (double (height f))]
    (doseq [{:keys [m n amp omega phase]} modes]
      (let [ku (double (* amp tau (/ n h) 100))
            kv (double (* amp tau (/ m w) 100))
            base (double (+ (* omega t) phase))]
        (when-not (and (zero? ku) (zero? kv))
          (dotimes [j ny]
            (dotimes [i nx]
              (let [k   (+ i (* nx j))
                    arg (+ base (* tau (+ (/ (* m (* (+ i 0.5) cs)) w)
                                          (/ (* n (* (+ j 0.5) cs)) h))))
                    c   (Math/cos arg)]
                (aset bu k (+ (aget bu k) (* ku c)))
                (aset bv k (- (aget bv k) (* kv c)))))))))))

(defn step
  "One tick of the water at time `t`. `pushes` are [x y fx fy] (a
  creature shoving the water), `spins` are [x y s]. `opts`:
  :pull (how fast the water follows the background current), :viscosity
  (0-1 smoothing), :damping (speed kept per tick), :iterations
  (pressure passes)."
  [{:keys [nx ny cs] :as f} t pushes spins
   {:keys [pull viscosity damping iterations]
    :or   {pull 0.01 viscosity 0.15 damping 0.995 iterations 10}}]
  (let [n   (* nx ny)
        pull (double pull) viscosity (double viscosity) damping (double damping)
        ^ints W (:west f) ^ints E (:east f) ^ints N (:north f) ^ints S (:south f)
        ^doubles u0 (:u f)
        ^doubles v0 (:v f)
        ^doubles u1 (double-array n)
        ^doubles v1 (double-array n)]
    ;; 1. follow the background current a little
    (background-into! f t u1 v1)
    (dotimes [k n]
      (aset u1 k (+ (aget u0 k) (* pull (- (aget u1 k) (aget u0 k)))))
      (aset v1 k (+ (aget v0 k) (* pull (- (aget v1 k) (aget v0 k))))))
    ;; 2. the creatures' pushes and swirls
    (doseq [[x y fx fy] pushes] (splat! u1 v1 nx ny cs x y fx fy))
    (doseq [[x y s] spins] (spin! u1 v1 nx ny cs x y s))
    ;; 3. advect: each cell takes the velocity from where its water came from
    (let [^doubles u2 (double-array n)
          ^doubles v2 (double-array n)]
      (dotimes [j ny]
        (dotimes [i nx]
          (let [k  (+ i (* nx j))
                px (- (* (+ i 0.5) cs) (aget u1 k))
                py (- (* (+ j 0.5) cs) (aget v1 k))]
            (aset u2 k (double (sample-array u1 nx ny cs px py)))
            (aset v2 k (double (sample-array v1 nx ny cs px py))))))
      ;; 4. viscosity: blend each cell toward its neighbours
      (let [^doubles u3 (double-array n)
            ^doubles v3 (double-array n)
            keep (- 1.0 viscosity)
            share (* 0.25 viscosity)]
        (dotimes [k n]
          (let [w (aget W k) e (aget E k) no (aget N k) so (aget S k)]
            (aset u3 k (+ (* keep (aget u2 k))
                          (* share (+ (aget u2 w) (aget u2 e) (aget u2 no) (aget u2 so)))))
            (aset v3 k (+ (* keep (aget v2 k))
                          (* share (+ (aget v2 w) (aget v2 e) (aget v2 no) (aget v2 so)))))))
        ;; 5. pressure: remove most of the divergence
        (let [^doubles div (double-array n)
              ^doubles pa (double-array n)
              ^doubles pb (double-array n)]
          (dotimes [k n]
            (aset div k (* 0.5 (+ (- (aget u3 (aget E k)) (aget u3 (aget W k)))
                                  (- (aget v3 (aget S k)) (aget v3 (aget N k)))))))
          (dotimes [it iterations]
            (let [^doubles old (if (even? it) pa pb)
                  ^doubles new (if (even? it) pb pa)]
              (dotimes [k n]
                (aset new k (* 0.25 (- (+ (aget old (aget W k)) (aget old (aget E k))
                                          (aget old (aget N k)) (aget old (aget S k)))
                                       (aget div k)))))))
          (let [^doubles pr (if (even? iterations) pa pb)
                ^doubles u4 (double-array n)
                ^doubles v4 (double-array n)]
            (dotimes [k n]
              (aset u4 k (* damping (- (aget u3 k) (* 0.5 (- (aget pr (aget E k)) (aget pr (aget W k)))))))
              (aset v4 k (* damping (- (aget v3 k) (* 0.5 (- (aget pr (aget S k)) (aget pr (aget N k))))))))
            (assoc f :u u4 :v v4)))))))

(defn speed-at
  "How fast the water moves at (x, y)."
  [f x y]
  (let [[u v] (sample f x y)] (Math/hypot u v)))
