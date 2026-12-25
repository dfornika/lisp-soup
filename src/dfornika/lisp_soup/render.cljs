(ns dfornika.lisp-soup.render
  "Draws the soup with PixiJS: each particle a soft glowing dot tinted by
  its kind, bonds as faint lines, and behind them drifting motes that
  show which way the water is moving."
  (:require ["pixi.js" :as pixi]
            [dfornika.lisp-soup.chem :as chem]
            [dfornika.lisp-soup.fluid :as fluid]
            [dfornika.lisp-soup.membrane :as membrane]
            [dfornika.lisp-soup.palette :as palette]))

(def background-color 0x05050a)
(def mote-count 480)

;; {:app :layers {...} :texture :motes [...] :area [...]}

(defn- wrap [x size] (let [m (mod x size)] (if (neg? m) (+ m size) m)))

(defn- delta
  "The shortest way from a to b on a ring of `size`."
  [a b size]
  (let [d (- b a) h (/ size 2)]
    (cond (> d h) (- d size) (< d (- h)) (+ d size) :else d)))
(defonce !pixi (atom nil))
(defonce !host (atom nil))
(defonce !observer (atom nil))

;; ---------------------------------------------------------------------
;; Setup

(defn- glow-texture []
  (let [size 64
        half (/ size 2)
        ^js canvas (js/document.createElement "canvas")
        _    (set! (.-width canvas) size)
        _    (set! (.-height canvas) size)
        ^js ctx (.getContext canvas "2d")
        ^js grad (.createRadialGradient ctx half half 0 half half half)]
    (.addColorStop grad 0.0 "rgba(255,255,255,1)")
    (.addColorStop grad 0.25 "rgba(255,255,255,0.6)")
    (.addColorStop grad 0.6 "rgba(255,255,255,0.15)")
    (.addColorStop grad 1.0 "rgba(255,255,255,0)")
    (set! (.-fillStyle ctx) grad)
    (.fillRect ctx 0 0 size size)
    (.from pixi/Texture canvas)))

(defn- show-in-host! []
  (when-let [^js app (:app @!pixi)]
    (when-let [^js host @!host]
      (.appendChild host (.-canvas app))
      (set! (.-resizeTo app) host)
      (some-> ^js @!observer (.disconnect))
      (when (exists? js/ResizeObserver)
        (let [obs (js/ResizeObserver. (fn [_] (when (.-resize app) (.resize app))))]
          (.observe obs host)
          (reset! !observer obs))))))

(defn attach! [el]
  (reset! !host el)
  (show-in-host!))

(defn detach! []
  (reset! !host nil)
  (some-> ^js @!observer (.disconnect))
  (when-let [^js app (:app @!pixi)]
    (set! (.-resizeTo app) nil)
    (.remove (.-canvas app))))

(defn create!
  "Start Pixi once; `on-tick` runs every frame."
  [on-tick]
  (when-not @!pixi
    (let [^js app (pixi/Application.)]
      (reset! !pixi {:app nil})
      (-> (.init app #js {:background  background-color
                          :antialias   true
                          :autoDensity true
                          :resolution  (min 2 (or js/window.devicePixelRatio 1))
                          :width       800
                          :height      600})
          (.then
           (fn []
             (let [^js stage (.-stage app)
                   world-layer (pixi/Container.)
                   bg     (pixi/Graphics.)
                   light  (pixi/Container.)
                   motes  (pixi/Container.)
                   colonies (pixi/Container.)
                   marks  (pixi/Container.)
                   tethers (pixi/Graphics.)
                   bonds  (pixi/Graphics.)
                   halos  (pixi/Container.)
                   dots   (pixi/Container.)
                   ring   (pixi/Graphics.)
                   sparks (pixi/Container.)
                   mask   (pixi/Graphics.)
                   tex    (glow-texture)]
               (set! (.-blendMode motes) "add")
               (set! (.-blendMode dots) "add")
               (set! (.-blendMode halos) "add")
               (set! (.-blendMode light) "add")
               (set! (.-blendMode bonds) "add")
               (set! (.-blendMode sparks) "add")
               (set! (.-blendMode colonies) "add")
               (set! (.-blendMode marks) "add")
               (set! (.-blendMode tethers) "add")
               (doseq [c [bg light motes colonies (membrane/setup! app tex) halos tethers bonds dots marks sparks ring]
                       :when c]
                 (.addChild world-layer c))
               (.addChild stage world-layer)
               ;; nothing drawn outside the world's edges
               (.addChild stage mask)
               (set! (.-mask world-layer) mask)
               (reset! !pixi {:app       app
                              :texture   tex
                              :layers    {:world world-layer :bg bg :mask mask :light light
                                          :motes motes :ring ring :colonies colonies :tethers tethers :marks marks
                                          :bonds bonds :halos halos :dots dots :sparks sparks}
                              :motes     nil
                              :size      nil})
               (.add (.-ticker app) (fn [ticker] (on-tick ticker)))
               (show-in-host!))))))))

;; ---------------------------------------------------------------------
;; The view
;;
;; At zoom 1 the whole world fits the canvas. Zooming in shows less of it
;; around a centre point (:cx, :cy) in world units. The world wraps, so
;; the centre can move anywhere: everything is drawn at its copy nearest
;; the centre, and the view never shows more than one world's width, so
;; nothing needs drawing twice.

(def min-zoom 1.0)
(def max-zoom 10.0)

;; {:zoom :cx :cy}; a nil centre means the world's middle
(defonce !view (atom {:zoom 1.0 :cx nil :cy nil}))

(defn- screen-size []
  (when-let [^js app (:app @!pixi)]
    (let [^js screen (.-screen app)]
      [(.-width screen) (.-height screen)])))

(defn- view [w]
  (when-let [[sw sh] (screen-size)]
    (let [{:keys [zoom cx cy]} @!view
          fit (min (/ sw (:w w)) (/ sh (:h w)))
          s   (* fit zoom)
          cx  (or cx (/ (:w w) 2))
          cy  (or cy (/ (:h w) 2))
          ;; the part of the world on screen, at most one world wide
          vw  (min (:w w) (/ sw s))
          vh  (min (:h w) (/ sh s))]
      {:scale s :cx cx :cy cy
       :ox (- (/ sw 2) (* cx s))
       :oy (- (/ sh 2) (* cy s))
       :x0 (- cx (/ vw 2)) :y0 (- cy (/ vh 2)) :vw vw :vh vh})))

(defn- near
  "The copy of coordinate `x` nearest the view centre `c`, on a ring of
  `size`."
  [c x size]
  (+ c (delta c x size)))

(defn zoomed? [] (> (:zoom @!view) 1.0001))

(defn follow!
  "Ease the view's centre toward world point (x, y), the short way round
  the wrap. `k` (0-1) is how much of the gap to close this frame."
  [w x y k]
  (let [{:keys [cx cy]} @!view
        cx (or cx (/ (:w w) 2))
        cy (or cy (/ (:h w) 2))]
    (swap! !view assoc
           :cx (wrap (+ cx (* k (delta cx x (:w w)))) (:w w))
           :cy (wrap (+ cy (* k (delta cy y (:h w)))) (:h w)))))

(defn reset-view! [] (reset! !view {:zoom 1.0 :cx nil :cy nil}))

(defn pan!
  "Move the view by (dx, dy) screen pixels, the way a drag moves it."
  [w dx dy]
  (when-let [{:keys [scale cx cy]} (view w)]
    (swap! !view assoc
           :cx (wrap (- cx (/ dx scale)) (:w w))
           :cy (wrap (- cy (/ dy scale)) (:h w)))))

(defn zoom-at!
  "Zoom by `factor` keeping the world point under screen (sx, sy) still."
  [w sx sy factor]
  (when-let [{:keys [scale cx cy]} (view w)]
    (let [[sw sh] (screen-size)
          z0 (:zoom @!view)
          z1 (max min-zoom (min max-zoom (* z0 factor)))
          k  (/ z0 z1)
          ;; the point under the pointer, relative to the centre
          px (/ (- sx (/ sw 2)) scale)
          py (/ (- sy (/ sh 2)) scale)]
      (swap! !view assoc
             :zoom z1
             :cx (wrap (+ cx (* px (- 1 k))) (:w w))
             :cy (wrap (+ cy (* py (- 1 k))) (:h w))))))

(defn canvas-size
  "[width height] of the canvas in CSS pixels, once it has one."
  []
  (when-let [^js host (and (:layers @!pixi) @!host)]
    (let [w (.-clientWidth host) h (.-clientHeight host)]
      (when (and (> w 50) (> h 50))
        [w h]))))

(defn screen->world
  "World coordinates of a point on the canvas, and the scale."
  [w sx sy]
  (when-let [{:keys [scale ox oy]} (view w)]
    {:x (wrap (/ (- sx ox) scale) (:w w))
     :y (wrap (/ (- sy oy) scale) (:h w))
     :scale scale}))

;; ---------------------------------------------------------------------
;; Light and motes

(defn- move-motes! [w steps {:keys [cx cy]}]
  (let [{:keys [layers texture motes]} @!pixi
        ^js layer (:motes layers)
        motes (or motes
                  (let [m (vec (repeatedly mote-count
                                           (fn [] #js {:x (* (js/Math.random) (:w w))
                                                       :y (* (js/Math.random) (:h w))})))]
                    (doseq [_ m]
                      (let [^js s (pixi/Sprite. texture)]
                        (.set (.-anchor s) 0.5)
                        (.set (.-scale s) 0.09 0.09)
                        (set! (.-tint s) 0x9fc4ff)
                        (set! (.-alpha s) 0.5)
                        (.addChild layer s)))
                    (swap! !pixi assoc :motes m)
                    m))
        kids (.-children layer)
        f    (:fluid w)]
    (doseq [[i ^js m] (map-indexed vector motes)]
      (when (pos? steps)
        (let [[u v] (fluid/sample f (.-x m) (.-y m))]
          (set! (.-x m) (wrap (+ (.-x m) (* steps u 1.4)) (:w w)))
          (set! (.-y m) (wrap (+ (.-y m) (* steps v 1.4)) (:h w)))))
      (.set (.-position ^js (aget kids i)) (near cx (.-x m) (:w w)) (near cy (.-y m) (:h w))))))

;; ---------------------------------------------------------------------
;; Sparks
;;
;; Each reaction flashes and throws out a few bright sparks that fly off,
;; slow down and fade. They live in world units, like the particles, and
;; are only drawing: the soup doesn't know about them.

(def ^:private max-sparks 900)
(def ^:private spark-tints [0xffffff 0xfff3c4 0xffd27a 0xffb36b 0xcfe6ff])

(defn- spark-sprite! [^js layer texture]
  (let [kids (.-children layer)
        free (some (fn [^js s] (when-not (.-visible s) s)) (array-seq kids))]
    (or free
        (when (< (.-length kids) max-sparks)
          (let [^js s (pixi/Sprite. texture)]
            (.set (.-anchor s) 0.5)
            (.addChild layer s)
            s)))))

(defn- spawn-sparks!
  "A flash and a spray of sparks at (x, y), more and faster for a bigger
  `burst`."
  [x y burst]
  (let [{:keys [layers texture]} @!pixi
        ^js layer (:sparks layers)
        b (max 0.3 (min 16.0 burst))
        big? (>= b 4)]
    ;; the flash: one big soft glow that's gone in a blink
    (when-let [^js s (spark-sprite! layer texture)]
      (set! (.-visible s) true)
      (set! (.-tint s) 0xfff6dc)
      (set! (.-spark s) #js {:x x :y y :vx 0 :vy 0 :life 0
                             :max (+ 7 (* 3 (js/Math.min b 3)) (if big? (* 2 b) 0))
                             :size (* 0.55 (+ 0.6 (js/Math.min b 3)) (if big? (js/Math.sqrt (/ b 3)) 1))
                             :flash true}))
    ;; a cracker also leaves a slow white-hot core
    (when big?
      (when-let [^js s (spark-sprite! layer texture)]
        (set! (.-visible s) true)
        (set! (.-tint s) 0xffffff)
        (set! (.-spark s) #js {:x x :y y :vx 0 :vy 0 :life 0 :max (+ 20 (* 3 b))
                               :size (* 0.35 (js/Math.sqrt b)) :flash true})))
    (dotimes [_ (js/Math.min 120 (+ 3 (js/Math.round (* 4 b (js/Math.random))) (js/Math.round (* 2 b))
                                   (if big? (js/Math.round (* 4 b)) 0)))]
      (when-let [^js s (spark-sprite! layer texture)]
        (let [a  (* 2 js/Math.PI (js/Math.random))
              sp (* (+ 0.8 (* 2.2 (js/Math.random))) (+ 0.7 (* 0.4 (js/Math.min b 3)))
                    (if big? (js/Math.sqrt (/ b 3)) 1))]
          (set! (.-visible s) true)
          (set! (.-tint s) (nth spark-tints (js/Math.floor (* (count spark-tints) (js/Math.random)))))
          (set! (.-spark s) #js {:x x :y y
                                 :vx (* sp (js/Math.cos a)) :vy (* sp (js/Math.sin a))
                                 :life 0 :max (* (+ 14 (* 26 (js/Math.random))) (if big? 1.6 1))
                                 :size (+ 0.05 (* 0.05 (js/Math.random))) :flash false}))))))

(defn- move-sparks!
  "Age the sparks by `frames` and place them around the view centre."
  [cw frames {:keys [cx cy]}]
  (let [^js layer (get-in @!pixi [:layers :sparks])]
    (doseq [^js s (array-seq (.-children layer))]
      (when (.-visible s)
        (let [^js p (.-spark s)
              life (+ (.-life p) frames)]
          (if (>= life (.-max p))
            (set! (.-visible s) false)
            (let [k (- 1 (/ life (.-max p)))
                  drag (js/Math.pow 0.9 frames)]
              (set! (.-life p) life)
              (set! (.-x p) (+ (.-x p) (* frames (.-vx p))))
              (set! (.-y p) (+ (.-y p) (* frames (.-vy p))))
              (set! (.-vx p) (* drag (.-vx p)))
              (set! (.-vy p) (* drag (.-vy p)))
              (.set (.-position s) (near cx (.-x p) (:w cw)) (near cy (.-y p) (:h cw)))
              (if (.-flash p)
                (let [sc (* (.-size p) (+ 0.4 (* 0.6 k)))]
                  (.set (.-scale s) sc sc)
                  (set! (.-alpha s) (* 0.9 k k)))
                (let [sc (* (.-size p) (+ 0.5 (* 0.5 k)))]
                  (.set (.-scale s) sc sc)
                  ;; a little flicker, like a real spark
                  (set! (.-alpha s) (* k (+ 0.7 (* 0.3 (js/Math.random))))))))))))))

(defn- new-events
  "The soup's reactions since the last frame drew, and remember where
  we've got to."
  [cw]
  (let [seen (:seen @!pixi)
        evs  (:events cw)
        ;; a new soup starts its ticks again
        seen (if (and seen (> seen (:tick cw))) -1 (or seen -1))
        fresh (filterv (fn [[t]] (> t seen)) evs)]
    (swap! !pixi assoc :seen (if (seq evs) (max seen (first (peek evs))) seen))
    fresh))

;; ---------------------------------------------------------------------
;; Dividing cells

(def ^:private pinch-life
  "Ticks a cell takes to pinch in two once its copy is done."
  36)

(defn- dividing
  "The cells dividing now, in view coordinates: [{:p [x y] :q [x y]
  :k progress :pinch 0-1 :lin lineage :roots [parent copy]}]. :p and :q
  are the middles of the parent and the copy; a copy that's done pinches
  off over `pinch-life` ticks."
  [cw roots {:keys [cx cy]}]
  (let [{:keys [n w h tick]} cw
        ^doubles xs (:x cw) ^doubles ys (:y cw)
        ^ints roots roots
        growing (chem/dividing cw)
        parting (filter (fn [[t]] (< (- tick t) pinch-life)) (:divisions cw))]
    (when (or (seq growing) (seq parting))
      (let [sx (js/Float64Array. n) sy (js/Float64Array. n) k (js/Int32Array. n)]
        ;; each cluster's middle, from its root the short way round, so
        ;; one lying across the wrap-around edge isn't split in two
        (dotimes [i n]
          (let [r (aget roots i)]
            (aset sx r (+ (aget sx r) (delta (aget xs r) (aget xs i) w)))
            (aset sy r (+ (aget sy r) (delta (aget ys r) (aget ys i) h)))
            (aset k r (inc (aget k r)))))
        (let [mid (fn [r] [(+ (near cx (aget xs r) w) (/ (aget sx r) (aget k r)))
                           (+ (near cy (aget ys r) h) (/ (aget sy r) (aget k r)))])
              one (fn [c ch prog pinch l]
                    (let [a (aget roots c) b (aget roots ch)]
                      (when (not= a b)
                        (let [[px py :as p] (mid a) [qx qy :as q] (mid b)]
                          ;; (a pair that's ended up far apart, round the
                          ;; wrap or torn by the current, isn't drawn joined)
                          (when (< (js/Math.hypot (- qx px) (- qy py)) 140)
                            {:p p :q q :k prog :pinch pinch :lin l :roots [a b]})))))]
          (into (vec (keep (fn [[c ch prog l]] (one c ch prog 0 l)) growing))
                (keep (fn [[t c ch _ _ l]] (one c ch 1 (/ (- tick t) pinch-life) l)) parting)))))))

(defn- lineage-tint
  "The colour cells of lineage `l` are drawn in."
  [l]
  (palette/hsl->rgb (mod (* 0.618034 l) 1.0) 0.5 0.6))

(defn- draw-links!
  "With cells off: a soft glowing link between each dividing pair,
  thinning as it pinches."
  [divs scale]
  (let [^js ring (get-in @!pixi [:layers :ring])]
    (doseq [{[px py] :p [qx qy] :q :keys [pinch lin]} divs]
      (let [k (- 1 pinch)]
        (-> ring (.moveTo px py) (.lineTo qx qy)
            (.stroke #js {:width (* 2.4 k) :color (lineage-tint lin) :alpha (* 0.1 k) :cap "round"}))
        (-> ring (.moveTo px py) (.lineTo qx qy)
            (.stroke #js {:width (max (/ 1 scale) (* 0.7 k)) :color (lineage-tint lin) :alpha (* 0.35 k) :cap "round"}))))))

(defn- draw-family!
  "A ring round every cluster whose birth is in `lit` (a family picked in
  the tree), in view coordinates."
  [cw roots lit {:keys [cx cy scale]}]
  (when (seq lit)
    (let [{:keys [n w h]} cw
          ^ints born (:born cw) ^ints roots roots
          ^doubles xs (:x cw) ^doubles ys (:y cw)
          sx (js/Float64Array. n) sy (js/Float64Array. n) k (js/Int32Array. n)
          ^js ring (get-in @!pixi [:layers :ring])]
      (dotimes [i n]
        (let [r (aget roots i)]
          (when (contains? lit (aget born r))
            (aset sx r (+ (aget sx r) (delta (aget xs r) (aget xs i) w)))
            (aset sy r (+ (aget sy r) (delta (aget ys r) (aget ys i) h)))
            (aset k r (inc (aget k r))))))
      (dotimes [r n]
        (let [m (aget k r)]
          (when (>= m 2)
            (-> ring (.circle (+ (near cx (aget xs r) w) (/ (aget sx r) m))
                              (+ (near cy (aget ys r) h) (/ (aget sy r) m))
                              (+ 12 (* 6 (js/Math.sqrt m))))
                (.stroke #js {:width (/ 1.6 scale) :color 0xffffff :alpha 0.7}))))))))

(defn- new-divisions
  "Divisions that finished since the last frame drew."
  [cw]
  (let [seen (:seen-div @!pixi)
        ds   (:divisions cw)
        seen (if (and seen (> seen (:tick cw))) -1 (or seen -1))
        fresh (filterv (fn [[t]] (> t seen)) ds)]
    (swap! !pixi assoc :seen-div (if (seq ds) (max seen (first (peek ds))) seen))
    fresh))

(defn- spawn-birth-flash!
  "A soft flash where two cells have just parted, in their lineage's
  colour, with a few slow sparks."
  [x y l]
  (let [{:keys [layers texture]} @!pixi
        ^js layer (:sparks layers)
        tint (lineage-tint l)]
    (when-let [^js s (spark-sprite! layer texture)]
      (set! (.-visible s) true)
      (set! (.-tint s) 0xffffff)
      (set! (.-spark s) #js {:x x :y y :vx 0 :vy 0 :life 0 :max 26 :size 0.55 :flash true}))
    (when-let [^js s (spark-sprite! layer texture)]
      (set! (.-visible s) true)
      (set! (.-tint s) tint)
      (set! (.-spark s) #js {:x x :y y :vx 0 :vy 0 :life 0 :max 40 :size 1.1 :flash true}))
    (dotimes [_ 7]
      (when-let [^js s (spark-sprite! layer texture)]
        (let [a  (* 2 js/Math.PI (js/Math.random))
              sp (+ 0.3 (* 0.5 (js/Math.random)))]
          (set! (.-visible s) true)
          (set! (.-tint s) tint)
          (set! (.-spark s) #js {:x x :y y :vx (* sp (js/Math.cos a)) :vy (* sp (js/Math.sin a))
                                 :life 0 :max (+ 24 (* 20 (js/Math.random)))
                                 :size 0.08 :flash false}))))))

(def ^:private bite-kind (.indexOf (clj->js (map str chem/kinds)) "bite"))

;; ---------------------------------------------------------------------
;; Phenotypes

(defn- mix3 [[r1 g1 b1] [r2 g2 b2] t]
  [(+ r1 (* t (- r2 r1))) (+ g1 (* t (- g2 g1))) (+ b1 (* t (- b2 b1)))])

(defn- rgb->int [[r g b]]
  (+ (* 65536 (js/Math.round (* 255 (min 1 (max 0 r)))))
     (* 256 (js/Math.round (* 255 (min 1 (max 0 g)))))
     (js/Math.round (* 255 (min 1 (max 0 b))))))

(def ^:private plain-rgb [0.5 0.5 0.56])
(def ^:private hunter-rgb [1.0 0.18 0.12])
(def ^:private shell-rgb [0.35 0.65 1.0])
(def ^:private venom-rgb [0.5 1.0 0.1])

(defn phenotype-tint
  "A cell's colour by what it is rather than whose it is: plain grey,
  red for a hunter (redder the sharper its fang), pale blue for a shell,
  acid green for venom, blended where a cell has more than one."
  [hunter? fang shell venom]
  (let [h (if hunter? (min 1 (+ 0.75 (* 2.5 fang))) 0)
        s (min 1 (* 5 shell))
        v (min 1 (* 5 venom))
        sum (+ h s v)]
    (rgb->int
     (if (< sum 0.001)
       plain-rgb
       (let [mixed (mapv (fn [a b c] (/ (+ (* h a) (* s b) (* v c)) sum)) hunter-rgb shell-rgb venom-rgb)]
         (mix3 plain-rgb mixed (min 1 sum)))))))

(defn- phenotypes
  "Each particle's cell's phenotype colour (see `phenotype-tint`)."
  [cw ^ints cells]
  (let [{:keys [n ^ints kind]} cw
        ^doubles fang (:fang cw) ^doubles shell (:shell cw) ^doubles venom (:venom cw)
        hunter (js/Uint8Array. n)
        out (js/Uint32Array. n)
        cache (js/Map.)]
    (dotimes [i n] (when (== (aget kind i) bite-kind) (aset hunter (aget cells i) 1)))
    (dotimes [i n]
      (let [c (aget cells i)]
        (aset out i (or (.get cache c)
                        (let [t (if fang
                                  (phenotype-tint (pos? (aget hunter c)) (aget fang i) (aget shell i) (aget venom i))
                                  (rgb->int plain-rgb))]
                          (.set cache c t)
                          t)))))
    out))

;; ---------------------------------------------------------------------
;; Colonies, and bites

(def ^:private link-kind (.indexOf (clj->js (map str chem/kinds)) "link"))

(def ^:private rope-segs 10)

;; the ropes, by the particle at their far end: #js {:link :pts :prev},
;; points in world units, kept near their link (unwrapped)
(defonce ^:private !ropes (js/Map.))

(defn- rope!
  "The rope for the tether from link `i` at (ax, ay) to the cell at
  (bx, by), both unwrapped, one step on: its middle points carried by
  the water and swinging with their own momentum, held to a length a
  little longer than the tether's rest length, so it sags when the cell
  comes close and pulls straight when it's far. Returns its points."
  [j i ax ay bx by rest fluid w h steps]
  (let [n (inc rope-segs)
        ^js old (.get !ropes j)
        seg (/ (* 1.12 rest) rope-segs)
        ;; a rope left behind by a jump (a fast-forward, a new soup, a
        ;; frame skipped) is laid out again
        sane? (fn [^js r]
                (let [^js pts (.-pts r)]
                  (every? (fn [k] (< (js/Math.hypot (delta ax (aget pts (* 2 k)) w) (delta ay (aget pts (inc (* 2 k))) h))
                                     (* 1.05 seg rope-segs)))
                          (range 1 rope-segs))))
        ^js rope (if (and old (== (.-link old) i) (sane? old))
                   old
                   (let [pts (js/Float64Array. (* 2 n))]
                     (dotimes [k n]
                       (let [t (/ k rope-segs)]
                         (aset pts (* 2 k) (+ ax (* t (- bx ax))))
                         (aset pts (inc (* 2 k)) (+ ay (* t (- by ay))))))
                     (let [r #js {:link i :pts pts :prev (js/Float64Array. pts)}]
                       (.set !ropes j r)
                       r)))
        ^js pts (.-pts rope) ^js prev (.-prev rope)]
    ;; keep the middle near the link, the short way round
    (doseq [k (range 1 rope-segs)]
      (let [x (aget pts (* 2 k)) y (aget pts (inc (* 2 k)))
            nx (+ ax (delta ax x w)) ny (+ ay (delta ay y h))]
        (aset prev (* 2 k) (+ (aget prev (* 2 k)) (- nx x)))
        (aset prev (inc (* 2 k)) (+ (aget prev (inc (* 2 k))) (- ny y)))
        (aset pts (* 2 k) nx) (aset pts (inc (* 2 k)) ny)))
    (when (pos? steps)
      (doseq [k (range 1 rope-segs)]
        (let [x (aget pts (* 2 k)) y (aget pts (inc (* 2 k)))
              [u v] (fluid/sample fluid (wrap x w) (wrap y h))
              ;; little damping: a slack rope keeps swinging and coils
              vx (* 0.96 (- x (aget prev (* 2 k))))
              vy (* 0.96 (- y (aget prev (inc (* 2 k)))))]
          (aset prev (* 2 k) x) (aset prev (inc (* 2 k)) y)
          (aset pts (* 2 k) (+ x vx (* 0.8 steps u)))
          (aset pts (inc (* 2 k)) (+ y vy (* 0.8 steps v))))))
    (aset pts 0 ax) (aset pts 1 ay)
    (aset pts (* 2 rope-segs) bx) (aset pts (inc (* 2 rope-segs)) by)
    ;; each segment back toward its length; the ends stay put
    (dotimes [_ 4]
      (dotimes [k rope-segs]
        (let [a (* 2 k) b (* 2 (inc k))
              dx (- (aget pts b) (aget pts a)) dy (- (aget pts (inc b)) (aget pts (inc a)))
              d (max 1e-6 (js/Math.hypot dx dy))
              f (/ (- d seg) d)
              first? (zero? k) last? (== k (dec rope-segs))]
          (when (> d seg)
            (cond
              first? (do (aset pts b (- (aget pts b) (* f dx))) (aset pts (inc b) (- (aget pts (inc b)) (* f dy))))
              last? (do (aset pts a (+ (aget pts a) (* f dx))) (aset pts (inc a) (+ (aget pts (inc a)) (* f dy))))
              :else (let [hf (* 0.5 f)]
                      (aset pts a (+ (aget pts a) (* hf dx))) (aset pts (inc a) (+ (aget pts (inc a)) (* hf dy)))
                      (aset pts b (- (aget pts b) (* hf dx))) (aset pts (inc b) (- (aget pts (inc b)) (* hf dy)))))))))
    (aset pts 0 ax) (aset pts 1 ay)
    (aset pts (* 2 rope-segs) bx) (aset pts (inc (* 2 rope-segs)) by)
    pts))

(defn- draw-colonies!
  "Colonies: the long soft tethers a link holds its cells on, always
  drawn, and a soft glow over every particle a link holds, one more for
  each link above it, the outer ones bigger and fainter, so cells inside
  colonies inside bigger colonies show as glows within glows."
  [cw {:keys [cx cy scale]} steps ^ints cells]
  (let [{:keys [layers texture]} @!pixi
        ;; cell sizes: only cells of two or more get the colony glow, so a
        ;; link holding many single particles doesn't blaze white
        csize (let [a (js/Int32Array. (:n cw))]
                (dotimes [i (:n cw)] (let [c (aget cells i)] (aset a c (inc (aget a c)))))
                a)
        ^js g (:tethers layers)
        rest (get-in cw [:rules :links :length] 50)
        fluid (:fluid cw)
        seen (js/Set.)
        ^js layer (:colonies layers)
        {:keys [n w h ^ints kind ^ints parent ^ints lin]} cw
        ^doubles xs (:x cw) ^doubles ys (:y cw)
        kids (.-children layer)
        used (volatile! 0)]
    (.clear g)
    (dotimes [j n]
      (let [i (aget parent j)]
        (when (and (>= i 0) (== (aget kind i) link-kind))
          ;; a tether
          ;; drawn as a rope; the child end is placed the short way round
          ;; from the link, so a tether across the world's wrap-around
          ;; edge isn't drawn right across the screen
          (let [ax (aget xs i) ay (aget ys i)
                pts (rope! j i ax ay (+ ax (delta ax (aget xs j) w)) (+ ay (delta ay (aget ys j) h))
                           rest fluid w h steps)
                ox (- (near cx ax w) ax) oy (- (near cy ay h) ay)
                tint (lineage-tint (aget lin j))]
            (.add seen j)
            ;; a smooth curve through the rope's points
            (let [trace! (fn []
                           (.moveTo g (+ ox (aget pts 0)) (+ oy (aget pts 1)))
                           (doseq [k (range 1 rope-segs)]
                             (let [x (+ ox (aget pts (* 2 k))) y (+ oy (aget pts (inc (* 2 k))))
                                   x2 (+ ox (aget pts (* 2 (inc k)))) y2 (+ oy (aget pts (inc (* 2 (inc k)))))]
                               (.quadraticCurveTo g x y (/ (+ x x2) 2) (/ (+ y y2) 2))))
                           (.lineTo g (+ ox (aget pts (* 2 rope-segs))) (+ oy (aget pts (inc (* 2 rope-segs))))))]
              (trace!)
              (.stroke g #js {:width 2.6 :color tint :alpha 0.12 :cap "round" :join "round"})
              (trace!)
              (.stroke g #js {:width (max (/ 0.8 scale) 0.9) :color tint :alpha 0.42 :cap "round" :join "round"}))))
        ;; how many links hold this particle, from the outermost in
        (let [depth (loop [q j d 0 k 0]
                      (let [p (aget parent q)]
                        (if (or (neg? p) (> k 64))
                          d
                          (recur p (if (== (aget kind p) link-kind) (inc d) d) (inc k)))))]
          (dotimes [level (if (>= (aget csize (aget cells j)) 2) depth 0)]
            (let [k @used
                  ^js s (or (aget kids k)
                            (let [^js s (pixi/Sprite. texture)]
                              (.set (.-anchor s) 0.5)
                              (.addChild layer s)
                              s))
                  ;; level 0 is the outermost colony: biggest and faintest
                  sc (- 2.4 (* 0.6 (min 2 level)))]
              (vswap! used inc)
              (set! (.-visible s) true)
              (.set (.-position s) (near cx (aget xs j) w) (near cy (aget ys j) h))
              (.set (.-scale s) sc sc)
              ;; fainter the more particles share the glow, so a big
              ;; colony doesn't blaze white
              (set! (.-alpha s) (/ (+ 0.03 (* 0.015 (min 2 level))) (js/Math.sqrt (aget csize (aget cells j)))))
              (set! (.-tint s) (lineage-tint (aget lin j))))))))
    (loop [k @used]
      (when (< k (.-length kids))
        (set! (.-visible ^js (aget kids k)) false)
        (recur (inc k))))
    ;; forget the ropes of tethers that are gone
    (doseq [k (es6-iterator-seq (.keys !ropes))]
      (when-not (.has seen k) (.delete !ropes k)))))


(defn- draw-traits!
  "The arms race, on the particles: a hunter's bite glows red, bigger and
  hotter the sharper its fang; a venomous cell's particles each carry a
  small acid-green glow. (Shells show in the membranes.)"
  [cw {:keys [cx cy]}]
  (let [{:keys [layers texture]} @!pixi
        ^js layer (:marks layers)
        {:keys [n w h ^ints kind]} cw
        ^doubles fang (:fang cw) ^doubles venom (:venom cw)
        ^doubles xs (:x cw) ^doubles ys (:y cw)
        kids (.-children layer)
        used (volatile! 0)
        mark! (fn [i sc a tint]
                (let [^js s (or (aget kids @used)
                                (let [^js s (pixi/Sprite. texture)]
                                  (.set (.-anchor s) 0.5)
                                  (.addChild layer s)
                                  s))]
                  (vswap! used inc)
                  (set! (.-visible s) true)
                  (.set (.-position s) (near cx (aget xs i) w) (near cy (aget ys i) h))
                  (.set (.-scale s) sc sc)
                  (set! (.-alpha s) a)
                  (set! (.-tint s) tint)))]
    (when (and fang venom)
      (dotimes [i n]
        (let [f (aget fang i) v (aget venom i)]
          (when (and (== (aget kind i) bite-kind) (> f 0.05))
            (mark! i (+ 0.22 (* 0.4 f)) (+ 0.35 (* 0.6 f)) 0xff3322))
          (when (> v 0.1)
            (mark! i 0.42 (* 0.3 v) 0xb6ff3a)))))
    (loop [k @used]
      (when (< k (.-length kids))
        (set! (.-visible ^js (aget kids k)) false)
        (recur (inc k))))))

(defn- new-bites
  "Bites since the last frame drew."
  [cw]
  (let [seen (:seen-bite @!pixi)
        bs   (:bites cw)
        seen (if (and seen (> seen (:tick cw))) -1 (or seen -1))
        fresh (filterv (fn [[t]] (> t seen)) bs)]
    (swap! !pixi assoc :seen-bite (if (seq bs) (max seen (first (peek bs))) seen))
    fresh))

(def ^:private bite-tints
  {:digest [0xff6b5a 0xffb08a] :graft [0x8affc1 0xd6ffe8] :cut [0xbcd4ff 0xffffff]
   ;; a bite turned by a shell, and a biter stung by its meal
   :blocked [0xe8eef8 0xc0c8d8] :stung [0xb6ff3a 0xeaff9a]})

(defn- spawn-bite!
  "A quick snap of sparks where something was bitten: red where it was
  digested, green where a branch was grafted on, pale blue where a
  tether was cut."
  [x y what]
  (let [{:keys [layers texture]} @!pixi
        ^js layer (:sparks layers)
        [a b] (get bite-tints what [0xffffff 0xffffff])]
    (when-let [^js s (spark-sprite! layer texture)]
      (set! (.-visible s) true)
      (set! (.-tint s) a)
      (set! (.-spark s) #js {:x x :y y :vx 0 :vy 0 :life 0 :max 14 :size 0.45 :flash true}))
    (dotimes [_ 6]
      (when-let [^js s (spark-sprite! layer texture)]
        (let [ang (* 2 js/Math.PI (js/Math.random))
              sp (+ 0.6 (js/Math.random))]
          (set! (.-visible s) true)
          (set! (.-tint s) b)
          (set! (.-spark s) #js {:x x :y y :vx (* sp (js/Math.cos ang)) :vy (* sp (js/Math.sin ang))
                                 :life 0 :max (+ 10 (* 10 (js/Math.random))) :size 0.07 :flash false}))))))

;; ---------------------------------------------------------------------
;; Chemistry

(defn- draw-light!
  "The light patches as soft warm glows, drawn at every copy across the
  wrap so they fade in at the edges."
  [cw]
  (let [{:keys [layers texture]} @!pixi
        ^js layer (:light layers)
        patches (chem/light-patches cw)
        need    (* 9 (count patches))]
    (while (< (.-length (.-children layer)) need)
      (let [^js s (pixi/Sprite. texture)]
        (.set (.-anchor s) 0.5)
        (set! (.-tint s) 0xffe9b0)
        (.addChild layer s)))
    (let [kids (.-children layer)]
      (doseq [[pi {:keys [x y r s]}] (map-indexed vector patches)
              [k [dx dy]] (map-indexed vector (for [dx [-1 0 1] dy [-1 0 1]] [dx dy]))]
        (let [^js sp (aget kids (+ (* 9 pi) k))
              sc (/ (* 2.6 r) 64)]
          (.set (.-position sp) (+ x (* dx (:w cw))) (+ y (* dy (:h cw))))
          (.set (.-scale sp) sc sc)
          (set! (.-alpha sp) (* 0.12 s)))))))

(def ^:private kind-tints
  (mapv #(palette/hsl->rgb % 0.85 0.62) chem/kind-hues))

(defn- draw-chem!
  "The particles as soft glowing dots tinted by kind, the bonds as faint
  lines, and a ring round each particle of the picked cluster."
  [cw {:keys [cx cy scale]} picked bonds glow?]
  (let [{:keys [layers texture]} @!pixi
        ^js layer (:dots layers)
        ^js g (:bonds layers)
        ^js ring (:ring layers)
        {:keys [n w h ^ints kind ^ints parent ^doubles glow]} cw
        ^doubles xs (:x cw) ^doubles ys (:y cw)
        kids (.-children layer)]
    ;; one sprite per particle, kept from frame to frame
    (when (not= n (.-length kids))
      (.removeChildren layer)
      (dotimes [_ n]
        (let [^js s (pixi/Sprite. texture)]
          (.set (.-anchor s) 0.5)
          (.set (.-scale s) 0.16 0.16)
          (.addChild layer s))))
    (let [kids (.-children layer)
          px (js/Float64Array. n) py (js/Float64Array. n)]
      (dotimes [i n]
        (let [x (near cx (aget xs i) w)
              y (near cy (aget ys i) h)
              ^js s (aget kids i)]
          (aset px i x) (aset py i y)
          (.set (.-position s) x y)
          ;; a glowing particle shines bigger
          (let [g (if glow (aget glow i) 0)
                sc (* 0.16 (+ 1 (* 1.6 g)))]
            (.set (.-scale s) sc sc))
          (set! (.-tint s) (nth kind-tints (aget kind i)))))
      ;; the glow: a big faint halo round each particle, which adds up
      ;; where they crowd, so a clump shines like a little nebula
      (let [^js hl (:halos layers)]
        (set! (.-visible hl) (boolean glow?))
        (when glow?
          (when (not= n (.-length (.-children hl)))
            (.removeChildren hl)
            (dotimes [_ n]
              (let [^js s (pixi/Sprite. texture)]
                (.set (.-anchor s) 0.5)
                (set! (.-alpha s) 0.045)
                (.addChild hl s))))
          (let [hk (.-children hl)]
            (dotimes [i n]
              (let [^js s (aget hk i)
                    g (if glow (aget glow i) 0)
                    sc (* 0.8 (+ 1 (* 0.8 g)))]
                (.set (.-position s) (aget px i) (aget py i))
                (.set (.-scale s) sc sc)
                (set! (.-tint s) (nth kind-tints (aget kind i))))))))
      (.clear g)
      ;; stiff bonds drawn thick, floppy tethers thin: three passes
      (let [^doubles stiff (:stiff cw)
            shown (case bonds :hidden 0 :faint 0.35 1)]
        (doseq [[lo hi width alpha] (when (pos? shown)
                                      [[0.0 0.4 0.7 0.28] [0.4 0.7 1.3 0.33] [0.7 1.01 2.0 0.38]])]
          (.beginPath g)
          (dotimes [j n]
            (let [i (aget parent j)
                  st (if stiff (aget stiff j) 0.5)]
              (when (and (>= i 0) (>= st lo) (< st hi))
                (let [x1 (aget px i) y1 (aget py i) x2 (aget px j) y2 (aget py j)]
                  ;; a bond across the view's edge would streak over everything
                  (when (and (< (js/Math.abs (- x1 x2)) (/ w 2)) (< (js/Math.abs (- y1 y2)) (/ h 2)))
                    (-> g (.moveTo x1 y1) (.lineTo x2 y2)))))))
          (.stroke g #js {:width width :color 0xb8c4ff :alpha (* shown alpha)})))
      (.clear ring)
      (when picked
        (let [members (chem/cluster cw (chem/root-of cw picked))]
          (doseq [i members]
            (-> ring (.circle (aget px i) (aget py i) 6)
                (.stroke #js {:width (/ 1.2 scale) :color 0xffffff :alpha 0.55})))
          ;; the picked cluster's bonds show even when the rest are hidden
          (when (not= bonds :lines)
            (.beginPath ring)
            (doseq [j members]
              (let [i (aget parent j)]
                (when (>= i 0)
                  (let [x1 (aget px i) y1 (aget py i) x2 (aget px j) y2 (aget py j)]
                    (when (and (< (js/Math.abs (- x1 x2)) (/ w 2)) (< (js/Math.abs (- y1 y2)) (/ h 2)))
                      (-> ring (.moveTo x1 y1) (.lineTo x2 y2)))))))
            (.stroke ring #js {:width (/ 1.4 scale) :color 0xffffff :alpha 0.5})))))))

(defn draw!
  "Draw chemistry soup `cw`: the water's motes, the particles and the
  sparks. `picked` is the index of a particle whose cluster to ring.
  `frames` is how many display frames went by. Returns the reactions
  that happened since the last call, as [tick x y burst]. `bonds` is
  how to draw the bonds: :lines, :faint or :hidden. `lit` is a set of
  births whose clusters get a ring (a family picked in the tree)."
  [cw steps picked frames bonds glow? membranes? lit colour-by]
  (when-let [{:keys [layers]} (and (:layers @!pixi) @!pixi)]
    (when-let [{:keys [scale ox oy x0 y0 vw vh] :as v} (view cw)]
      (let [^js wl (:world layers)
            ^js bg (:bg layers)
            ^js mask (:mask layers)]
        (.set (.-position wl) ox oy)
        (.set (.-scale wl) scale scale)
        (.set (.-position mask) ox oy)
        (.set (.-scale mask) scale scale)
        (let [area [x0 y0 vw vh]]
          (when-not (= area (:area @!pixi))
            (-> bg (.clear) (.rect x0 y0 vw vh) (.fill #js {:color 0x070812}))
            (-> mask (.clear) (.rect x0 y0 vw vh) (.fill #js {:color 0xffffff}))
            (swap! !pixi assoc :area area)))
        (draw-light! cw)
        (move-motes! cw steps v)
        (let [roots (chem/cluster-roots (:n cw) (:parent cw))
              cells (chem/cell-roots (:n cw) (:parent cw) (:kind cw))
              divs  (dividing cw roots v)
              cells? (and membranes? (membrane/ready?))]
          (draw-colonies! cw v steps cells)
          (draw-traits! cw v)
          (membrane/draw! cw v membranes? near cells divs
                          (when (= colour-by :phenotype) (phenotypes cw cells)))
          (doseq [[_ x y what] (new-bites cw)]
            (spawn-bite! x y what))
          (draw-chem! cw v picked bonds glow?)
          (when-not cells? (draw-links! divs scale))
          (draw-family! cw roots lit v)
          (doseq [[_ _ _ x y l] (new-divisions cw)]
            (spawn-birth-flash! x y l)))
        ;; the rings sent out by taps, faint and fading
        (let [^js ring (:ring layers) {:keys [cx cy]} v]
          (doseq [{:keys [x y age] :as wave} (:waves cw)]
            (let [k (- 1 (/ age chem/wave-life))]
              (-> ring (.circle (near cx x (:w cw)) (near cy y (:h cw)) (chem/wave-radius wave))
                  (.stroke #js {:width (/ 1.5 scale) :color 0xcfe6ff :alpha (* 0.35 k)})))))
        (let [fresh (new-events cw)]
          ;; a cascade of hundreds would be a white-out: show the last few
          (doseq [[_ x y b] (concat (filter #(>= (nth % 3) 4) fresh)
                                    (take-last 40 (remove #(>= (nth % 3) 4) fresh)))]
            (spawn-sparks! x y b))
          (move-sparks! cw frames v)
          fresh)))))

(defn membranes-available?
  "Whether this device can draw membranes (it needs WebGL 2)."
  []
  (:ok? @membrane/!status))

(defn show-cells-raw!
  "Show the cells' soft blobs without the outline filter (for checking
  a device)."
  [raw?]
  (membrane/show-raw! raw?))

(defn membranes-problem
  "Why this device can't draw membranes, if it can't."
  []
  (:reason @membrane/!status))

(defn forget!
  "Forget the drawings that belong to one soup (for a new one)."
  []
  (swap! !pixi assoc :motes nil :area nil :seen nil :seen-div nil :seen-bite nil)
  (membrane/forget!)
  (.clear !ropes)
  (doseq [k [:motes :dots :halos :sparks :colonies :marks]]
    (when-let [^js layer (get-in @!pixi [:layers k])]
      (.removeChildren layer))))
