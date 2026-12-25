(ns dfornika.lisp-soup.render
  "Draws the soup with PixiJS.

  Each creature is a tree of containers matching its body (see
  `dfornika.lisp-soup.body`): one per segment, each drawn once as a
  rounded, curved bar with a bolt where it joins its parent. Every frame
  only the containers move: the whole creature follows its position and
  heading, and each joint sways by how floppy its segment is. A creature
  is redrawn only when its body changes (a plasmid arriving).

  Behind them: soft patches of light, and drifting motes that show which
  way the water is moving."
  (:require ["pixi.js" :as pixi]
            [dfornika.lisp-soup.body :as body]
            [dfornika.lisp-soup.chem :as chem]
            [dfornika.lisp-soup.fluid :as fluid]
            [dfornika.lisp-soup.palette :as palette]
            [dfornika.lisp-soup.world :as world]))

(def background-color 0x05050a)
(def mote-count 480)

;; {:app :layers {...} :texture :creatures {id {...}} :motes [...] :view {...}}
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
                   beings (pixi/Container.)
                   bonds  (pixi/Graphics.)
                   dots   (pixi/Container.)
                   ring   (pixi/Graphics.)
                   mask   (pixi/Graphics.)
                   tex    (glow-texture)]
               (set! (.-blendMode light) "add")
               (set! (.-blendMode motes) "add")
               (set! (.-blendMode dots) "add")
               (set! (.-blendMode bonds) "add")
               (doseq [c [bg light motes beings bonds dots ring]] (.addChild world-layer c))
               (.addChild stage world-layer)
               ;; nothing drawn outside the world's edges
               (.addChild stage mask)
               (set! (.-mask world-layer) mask)
               (reset! !pixi {:app       app
                              :texture   tex
                              :layers    {:world world-layer :bg bg :light light :mask mask
                                          :motes motes :beings beings :ring ring
                                          :bonds bonds :dots dots}
                              :creatures {}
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
  (+ c (world/delta c x size)))

(defn zoomed? [] (> (:zoom @!view) 1.0001))

(defn follow!
  "Ease the view's centre toward world point (x, y), the short way round
  the wrap. `k` (0-1) is how much of the gap to close this frame."
  [w x y k]
  (let [{:keys [cx cy]} @!view
        cx (or cx (/ (:w w) 2))
        cy (or cy (/ (:h w) 2))]
    (swap! !view assoc
           :cx (world/wrap (+ cx (* k (world/delta cx x (:w w)))) (:w w))
           :cy (world/wrap (+ cy (* k (world/delta cy y (:h w)))) (:h w)))))

(defn reset-view! [] (reset! !view {:zoom 1.0 :cx nil :cy nil}))

(defn pan!
  "Move the view by (dx, dy) screen pixels, the way a drag moves it."
  [w dx dy]
  (when-let [{:keys [scale cx cy]} (view w)]
    (swap! !view assoc
           :cx (world/wrap (- cx (/ dx scale)) (:w w))
           :cy (world/wrap (- cy (/ dy scale)) (:h w)))))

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
             :cx (world/wrap (+ cx (* px (- 1 k))) (:w w))
             :cy (world/wrap (+ cy (* py (- 1 k))) (:h w))))))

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
    {:x (world/wrap (/ (- sx ox) scale) (:w w))
     :y (world/wrap (/ (- sy oy) scale) (:h w))
     :scale scale}))

;; ---------------------------------------------------------------------
;; Creatures

(def ^:private mark-colours
  {:act 0xfff3c4 :sense 0xc8f7ff :control 0xe9d1ff :math 0xb8c0d8 :num 0x8088a8 :sym 0x8088a8})

(defn- seg-colours [hue]
  {:col   (palette/hsl->rgb hue 0.62 0.52)
   :light (palette/hsl->rgb hue 0.85 0.78)
   :dark  (palette/hsl->rgb hue 0.45 0.2)
   :pale  (palette/hsl->rgb hue 0.7 0.66)})

(defn- draw-head!
  "A head: a soft bulb a little wider than its segment, bulging along
  `dir` (1 for +x, -1 for -x), centred near (x, 0)."
  [^js g x r dir {:keys [col light pale]}]
  (let [hx (+ x (* dir 0.3 r))]
    (-> g (.circle hx 0 (* 1.7 r)) (.fill #js {:color col :alpha 0.1}))
    (-> g (.ellipse hx 0 (* 1.12 r) (* 0.95 r)) (.fill #js {:color pale :alpha 0.96}))
    (-> g (.ellipse (- hx (* dir 0.12 r)) (* -0.25 r) (* 0.6 r) (* 0.4 r))
        (.fill #js {:color light :alpha 0.5}))))

(defn- draw-piece
  "One piece of a segment as a Graphics: a soft halo, the bar and a
  highlight along its curve, the dots for the atoms that fall on it, and
  on the first piece the bolt joining it to its parent (or the creature's
  head, for the root), on the last a head if the limb ends in one."
  [{:keys [width parent head depth] :as seg} {plen :len :keys [qx qy]} k n marks colours]
  (let [^js g (pixi/Graphics.)
        {:keys [col light dark]} colours
        path  (fn [] (-> g (.moveTo 0 0) (.quadraticCurveTo qx qy plen 0)))]
    (-> (path) (.stroke #js {:width (* 2.6 width) :color col :alpha 0.1 :cap "round"}))
    (-> (path) (.stroke #js {:width width :color col :alpha 0.92 :cap "round"}))
    (-> (path) (.stroke #js {:width (max 1 (* 0.3 width)) :color light :alpha 0.55 :cap "round"}))
    (doseq [[kind x y] marks]
      (-> g (.circle x y (* width (if (= kind :num) 0.14 0.2)))
          (.fill #js {:color (mark-colours kind 0xffffff) :alpha 0.85})))
    (when (zero? k)
      (if parent
        (let [r (max 2.2 (* 0.42 width))]
          (-> g (.circle 0 0 r) (.fill #js {:color dark :alpha 0.95}))
          (-> g (.circle 0 0 r) (.stroke #js {:width (max 0.8 (* 0.12 width)) :color 0xd8dcef :alpha 0.75}))
          (-> g (.circle 0 0 (* 0.35 r)) (.fill #js {:color 0xd8dcef :alpha 0.8})))
        ;; the root's start is the front of the creature: its head
        (draw-head! g 0 (max 3.2 (* 0.9 width)) -1 colours)))
    (when (and (= k (dec n)) (= head :end))
      (draw-head! g plen (max 2.4 (* 0.75 width)) 1 colours))
    (set! (.-zIndex g) (- depth))
    g))

(def ^:private tail-pieces 3)

(defn- draw-tail-piece
  "One of a tail's three pieces, thinner each time, the last ending in a
  small fin."
  [i tlen width {:keys [col light]}]
  (let [^js g (pixi/Graphics.)
        w (* width (nth [0.5 0.32 0.18] i))]
    (-> g (.moveTo 0 0) (.lineTo tlen 0)
        (.stroke #js {:width w :color col :alpha 0.85 :cap "round"}))
    (-> g (.moveTo 0 0) (.lineTo tlen 0)
        (.stroke #js {:width (max 0.6 (* 0.35 w)) :color light :alpha 0.45 :cap "round"}))
    (when (= i (dec tail-pieces))
      (-> g (.ellipse (* 1.1 tlen) 0 (* 0.75 tlen) (max 1.4 (* 0.42 width)))
          (.fill #js {:color col :alpha 0.35}))
      (-> g (.ellipse (* 1.1 tlen) 0 (* 0.45 tlen) (max 0.8 (* 0.18 width)))
          (.fill #js {:color light :alpha 0.35})))
    g))

(defn- build-creature
  "Containers for a creature's body. Every segment is a chain of piece
  containers, so it can bend in the middle as well as at its bolts, and
  every tail a chain of three. Returns the bits the frame loop moves:
  each bendable container with its rest angle and how it sways."
  [c]
  (let [{:keys [segments cx cy]} (:body c)
        ^js root   (pixi/Container.)
        ^js offset (pixi/Container.)
        joints     #js []
        add-joint! (fn [^js holder base amp flex s phase]
                     (set! (.-rotation holder) base)
                     (.push joints #js {:c holder :base base :amp amp :flex flex
                                        :phase (- (* 0.25 phase) (* 0.09 s))}))]
    (.set (.-position offset) (- cx) (- cy))
    (.addChild root offset)
    (reduce
     (fn [done {:keys [parent joint stiff pieces end-rot tail width hue phase marks] :as seg}]
       (let [colours  (seg-colours hue)
             floppy   (- 1 stiff)
             n        (count pieces)
             ;; where along the body (from the head) the segment starts
             s0       (if parent (:s-end (nth done parent)) 0.0)
             ;; the dots, sorted into the pieces they fall on
             nm       (count marks)
             placed   (group-by first
                                (map-indexed (fn [i kind]
                                               (let [[k x y] (body/piece-point pieces (/ (+ i 1) (+ nm 1)))]
                                                 [k kind x y]))
                                             marks))
             conts    (loop [k 0 prev nil s s0 acc []]
                        (if (= k n)
                          acc
                          (let [{plen :len rot :rot} (nth pieces k)
                                ^js h (pixi/Container.)]
                            (if (zero? k)
                              (let [{p-last :last p-end-rot :end-rot p-len :last-len} (when parent (nth done parent))]
                                (if parent
                                  (do (.set (.-position h) p-len 0)
                                      (.addChild ^js p-last h)
                                      (add-joint! h (+ p-end-rot joint rot)
                                                  (+ 0.06 (* 0.3 floppy)) (+ 0.08 (* 0.25 floppy)) s phase))
                                  (do (.addChild offset h)
                                      ;; the head barely sways: the body bends behind it
                                      (add-joint! h (+ joint rot) 0.04 0.0 s phase))))
                              (do (.set (.-position h) (:len (nth pieces (dec k))) 0)
                                  (.addChild ^js prev h)
                                  (add-joint! h rot (+ 0.04 (* 0.22 floppy)) (+ 0.05 (* 0.18 floppy)) s phase)))
                            (.addChild h (draw-piece seg (nth pieces k) k n
                                                     (map rest (get placed k)) colours))
                            (recur (inc k) h (+ s plen) (conj acc h)))))
             ^js last (peek conts)
             last-len (:len (peek pieces))
             s-end    (+ s0 (reduce + (map :len pieces)))]
         (when tail
           (let [tl (/ tail tail-pieces)]
             (loop [i 0 ^js host last x last-len base end-rot]
               (when (< i tail-pieces)
                 (let [^js h (pixi/Container.)]
                   (.set (.-position h) x 0)
                   (.addChild host h)
                   (add-joint! h base (nth [0.2 0.3 0.42] i) 0.3 (+ s-end (* i tl)) phase)
                   (.addChild h (draw-tail-piece i tl width colours))
                   (recur (inc i) h tl 0.0))))))
         (conj done {:last last :last-len last-len :end-rot end-rot :s-end s-end})))
     [] segments)
    (.set (.-scale root) 0.2 0.2)
    {:root root :joints joints :version (:body-version c)
     :motion #js {:clock 0 :bend 0 :t nil}}))

(defn- sync-creatures!
  "Add, rebuild and remove creature drawings to match the world."
  [w]
  (let [{:keys [creatures layers]} @!pixi
        ^js beings (:beings layers)
        live (into {} (map (juxt :id identity)) (:creatures w))
        ;; remove the dead
        kept (reduce-kv (fn [acc id d]
                          (if (and (live id) (= (:version d) (:body-version (live id))))
                            (assoc acc id d)
                            (do (.destroy ^js (:root d) #js {:children true})
                                acc)))
                        {} creatures)
        ;; draw the new and the changed
        all  (reduce (fn [acc c]
                       (if (contains? acc (:id c))
                         acc
                         (let [d (build-creature c)]
                           (.addChild beings (:root d))
                           (assoc acc (:id c) d))))
                     kept (:creatures w))]
    (swap! !pixi assoc :creatures all :synced w)))

(defn- move-creatures!
  "Move every creature drawing to its creature, and bend its body.

  Each container sways in a wave that runs from the head down the body,
  faster when the creature swims hard, wider in a strong current and on
  floppy segments. On top of that the whole body bends: away from the
  side the water pushes on, and behind a turn, so tails trail the way
  a turn came from. The bend is eased in, so bodies swing rather than
  snap."
  [w t {:keys [cx cy]}]
  (let [{:keys [creatures]} @!pixi
        f (:fluid w)]
    (doseq [c (:creatures w)]
      (when-let [{:keys [^js root joints ^js motion]} (get creatures (:id c))]
        (let [grow (min 1.0 (+ 0.25 (/ (:age c) 90)))
              ;; fade out at the end of life or when starving
              left (- (:max-age c) (:age c))
              fade (min 1.0 (/ left 120) (+ 0.35 (/ (:energy c) 4)))
              glow (/ (:glow c) 9)
              h    (:heading c)
              sh   (js/Math.sin h) ch (js/Math.cos h)
              [fu fv] (fluid/sample f (:x c) (:y c))
              ;; sideways to the creature: the water, and its own drift
              cross  (+ (* -1 sh fu) (* ch fv))
              vcross (+ (* -1 sh (:vx c)) (* ch (:vy c)))
              flow   (js/Math.hypot fu fv)
              thrust (min 9 (or (get-in c [:fx :thrust]) 0))
              last-t (.-t motion)
              dt     (if last-t (max 0 (min 0.1 (- t last-t))) 0)
              target (max -1.3 (min 1.3 (- (+ (* 2.2 cross) (* 0.4 vcross) (* 8 (:spin c))))))
              bend   (+ (.-bend motion) (* (- target (.-bend motion)) (min 1 (* 2.5 dt))))
              clock  (+ (.-clock motion) (* dt (+ 2.2 (* 0.4 thrust))))
              swing  (+ 1 (* 0.06 thrust) (* 0.8 (min 1 (* 1.6 flow))))]
          (set! (.-t motion) t)
          (set! (.-bend motion) bend)
          (set! (.-clock motion) clock)
          (.set (.-position root) (near cx (:x c) (:w w)) (near cy (:y c) (:h w)))
          (set! (.-rotation root) h)
          (.set (.-scale root) grow grow)
          (set! (.-alpha root) (max 0.15 (* fade (+ 0.8 (* 0.2 glow)))))
          (dotimes [i (.-length joints)]
            (let [^js j (aget joints i)
                  ^js holder (.-c j)]
              (set! (.-rotation holder)
                    (+ (.-base j)
                       (* (.-amp j) swing (js/Math.sin (+ clock (.-phase j))))
                       (* (.-flex j) bend))))))))))

;; ---------------------------------------------------------------------
;; Light and motes

(defn- draw-light! [w]
  (let [{:keys [layers texture]} @!pixi
        ^js layer (:light layers)
        patches (world/light-patches w)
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
          (.set (.-position sp) (+ x (* dx (:w w))) (+ y (* dy (:h w))))
          (.set (.-scale sp) sc sc)
          (set! (.-alpha sp) (* 0.2 s)))))))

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
          (set! (.-x m) (world/wrap (+ (.-x m) (* steps u 1.4)) (:w w)))
          (set! (.-y m) (world/wrap (+ (.-y m) (* steps v 1.4)) (:h w)))))
      (.set (.-position ^js (aget kids i)) (near cx (.-x m) (:w w)) (near cy (.-y m) (:h w))))))

;; ---------------------------------------------------------------------
;; Each frame

(declare show-mode!)

(defn draw!
  "Draw world `w`. `steps` is how many ticks passed since the last frame
  (for the motes), `selected` the id of the creature to ring."
  [w steps selected]
  (when-let [{:keys [layers]} (and (:layers @!pixi) @!pixi)]
    (when-let [{:keys [scale ox oy cx cy x0 y0 vw vh] :as v} (view w)]
      (let [^js wl (:world layers)
            ^js bg (:bg layers)
            ^js mask (:mask layers)
            ^js ring (:ring layers)
            t (/ (js/performance.now) 1000)]
        (show-mode! :creatures)
        (.set (.-position wl) ox oy)
        (.set (.-scale wl) scale scale)
        (.set (.-position mask) ox oy)
        (.set (.-scale mask) scale scale)
        ;; the background and the mask cover the part of the world in view
        (let [area [x0 y0 vw vh]]
          (when-not (= area (:area @!pixi))
            (-> bg (.clear) (.rect x0 y0 vw vh) (.fill #js {:color 0x070812}))
            (-> mask (.clear) (.rect x0 y0 vw vh) (.fill #js {:color 0xffffff}))
            (swap! !pixi assoc :area area)))
        (draw-light! w)
        (move-motes! w steps v)
        (when-not (identical? w (:synced @!pixi))
          (sync-creatures! w))
        (move-creatures! w t v)
        (.clear ring)
        (when-let [c (and selected (world/creature w selected))]
          (let [r (+ 10 (* 0.8 (get-in c [:body :radius])))]
            (-> ring (.circle (near cx (:x c) (:w w)) (near cy (:y c) (:h w)) r)
                (.stroke #js {:width (/ 1.5 scale) :color 0xffffff :alpha 0.6}))))))))

;; ---------------------------------------------------------------------
;; Chemistry

(defn- show-mode!
  "Show the layers for :creatures or :chem and hide the others."
  [mode]
  (let [{:keys [beings light bonds dots]} (:layers @!pixi)
        chem? (= mode :chem)]
    (set! (.-visible ^js beings) (not chem?))
    (set! (.-visible ^js light) (not chem?))
    (set! (.-visible ^js bonds) chem?)
    (set! (.-visible ^js dots) chem?)))

(def ^:private kind-tints
  (mapv #(palette/hsl->rgb % 0.85 0.62) chem/kind-hues))

(defn- draw-chem!
  "The particles as soft glowing dots tinted by kind, the bonds as faint
  lines, and a ring round each particle of the picked cluster."
  [cw {:keys [cx cy scale]} picked]
  (let [{:keys [layers texture]} @!pixi
        ^js layer (:dots layers)
        ^js g (:bonds layers)
        ^js ring (:ring layers)
        {:keys [n w h ^ints kind ^ints parent]} cw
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
          (set! (.-tint s) (nth kind-tints (aget kind i)))))
      (.clear g)
      (dotimes [j n]
        (let [i (aget parent j)]
          (when (>= i 0)
            (let [x1 (aget px i) y1 (aget py i) x2 (aget px j) y2 (aget py j)]
              ;; a bond across the view's edge would streak over everything
              (when (and (< (js/Math.abs (- x1 x2)) (/ w 2)) (< (js/Math.abs (- y1 y2)) (/ h 2)))
                (-> g (.moveTo x1 y1) (.lineTo x2 y2)))))))
      (.stroke g #js {:width 1.4 :color 0xb8c4ff :alpha 0.35})
      (.clear ring)
      (when picked
        (doseq [i (chem/cluster cw (chem/root-of cw picked))]
          (-> ring (.circle (aget px i) (aget py i) 6)
              (.stroke #js {:width (/ 1.2 scale) :color 0xffffff :alpha 0.55})))))))

(defn draw-chemistry!
  "Draw chemistry soup `cw`: the water's motes and the particles.
  `picked` is the index of a particle whose cluster to ring."
  [cw steps picked]
  (when-let [{:keys [layers]} (and (:layers @!pixi) @!pixi)]
    (when-let [{:keys [scale ox oy x0 y0 vw vh] :as v} (view cw)]
      (let [^js wl (:world layers)
            ^js bg (:bg layers)
            ^js mask (:mask layers)]
        (show-mode! :chem)
        (.set (.-position wl) ox oy)
        (.set (.-scale wl) scale scale)
        (.set (.-position mask) ox oy)
        (.set (.-scale mask) scale scale)
        (let [area [x0 y0 vw vh]]
          (when-not (= area (:area @!pixi))
            (-> bg (.clear) (.rect x0 y0 vw vh) (.fill #js {:color 0x070812}))
            (-> mask (.clear) (.rect x0 y0 vw vh) (.fill #js {:color 0xffffff}))
            (swap! !pixi assoc :area area)))
        (move-motes! cw steps v)
        (draw-chem! cw v picked)))))

(defn reset-creatures!
  "Forget every creature drawing (for a new soup)."
  []
  (doseq [[_ d] (:creatures @!pixi)]
    (.destroy ^js (:root d) #js {:children true}))
  (swap! !pixi assoc :creatures {} :motes nil :area nil :synced nil)
  (when-let [^js layer (get-in @!pixi [:layers :motes])]
    (.removeChildren layer)))
