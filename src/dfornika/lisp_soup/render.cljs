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
            [dfornika.lisp-soup.fluid :as fluid]
            [dfornika.lisp-soup.palette :as palette]
            [dfornika.lisp-soup.world :as world]))

(def background-color 0x05050a)
(def mote-count 320)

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
                   ring   (pixi/Graphics.)
                   mask   (pixi/Graphics.)
                   tex    (glow-texture)]
               (set! (.-blendMode light) "add")
               (set! (.-blendMode motes) "add")
               (doseq [c [bg light motes beings ring]] (.addChild world-layer c))
               (.addChild stage world-layer)
               ;; nothing drawn outside the world's edges
               (.addChild stage mask)
               (set! (.-mask world-layer) mask)
               (reset! !pixi {:app       app
                              :texture   tex
                              :layers    {:world world-layer :bg bg :light light :mask mask
                                          :motes motes :beings beings :ring ring}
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
(def max-zoom 6.0)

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

(defn- quad-point
  "The point `t` (0-1) along a segment's curve, in its own coordinates."
  [len curve t]
  (let [cx (/ len 2) cy (/ (* curve len) 2) u (- 1 t)]
    [(+ (* 2 u t cx) (* t t len))
     (* 2 u t cy)]))

(def ^:private mark-colours
  {:act 0xfff3c4 :sense 0xc8f7ff :control 0xe9d1ff :math 0xb8c0d8 :num 0x8088a8 :sym 0x8088a8})

(defn- draw-segment
  "One segment as a Graphics: a soft halo, the bar, a highlight down its
  middle, dots for the atoms in its list, and a bolt where it joins."
  [{:keys [len curve width hue marks parent depth]}]
  (let [^js g  (pixi/Graphics.)
        col    (palette/hsl->rgb hue 0.62 0.52)
        light  (palette/hsl->rgb hue 0.85 0.78)
        dark   (palette/hsl->rgb hue 0.45 0.2)
        cx     (/ len 2)
        cy     (/ (* curve len) 2)
        path   (fn [] (-> g (.moveTo 0 0) (.quadraticCurveTo cx cy len 0)))]
    (-> (path) (.stroke #js {:width (* 2.6 width) :color col :alpha 0.1 :cap "round"}))
    (-> (path) (.stroke #js {:width width :color col :alpha 0.92 :cap "round"}))
    (-> (path) (.stroke #js {:width (max 1 (* 0.3 width)) :color light :alpha 0.55 :cap "round"}))
    (let [n (count marks)]
      (doseq [[i kind] (map-indexed vector marks)]
        (let [[x y] (quad-point len curve (/ (+ i 1) (+ n 1)))
              r     (* width (if (= kind :num) 0.14 0.2))]
          (-> g (.circle x y r) (.fill #js {:color (mark-colours kind 0xffffff) :alpha 0.85})))))
    (if parent
      ;; the bolt joining it to its parent
      (let [r (max 2.2 (* 0.42 width))]
        (-> g (.circle 0 0 r) (.fill #js {:color dark :alpha 0.95}))
        (-> g (.circle 0 0 r) (.stroke #js {:width (max 0.8 (* 0.12 width)) :color 0xd8dcef :alpha 0.75}))
        (-> g (.circle 0 0 (* 0.35 r)) (.fill #js {:color 0xd8dcef :alpha 0.8})))
      ;; the head: a bright nucleus
      (do (-> g (.circle 0 0 (* 0.75 width)) (.fill #js {:color light :alpha 0.25}))
          (-> g (.circle 0 0 (* 0.42 width)) (.fill #js {:color 0xffffff :alpha 0.9}))))
    (set! (.-zIndex g) (- depth))
    g))

(defn- build-creature
  "Containers for a creature's body. Returns the bits the frame loop moves."
  [c]
  (let [{:keys [segments cx cy]} (:body c)
        ^js root   (pixi/Container.)
        ^js offset (pixi/Container.)
        joints     #js []]
    (.set (.-position offset) (- cx) (- cy))
    (.addChild root offset)
    (let [conts (reduce
                 (fn [acc {:keys [parent joint] :as s}]
                   (let [^js holder (pixi/Container.)
                         ^js parent-c (if parent (nth acc parent) offset)
                         base (if parent
                                (+ (body/end-tangent (:curve (nth segments parent))) joint)
                                joint)]
                     (when parent
                       (.set (.-position holder) (:len (nth segments parent)) 0))
                     (set! (.-rotation holder) base)
                     (.addChild holder (draw-segment s))
                     (.addChild parent-c holder)
                     (.push joints #js {:c holder :base base
                                        :amp (* 0.35 (- 1 (:stiff s)))
                                        :phase (+ (:phase s) (* 0.9 (:depth s)))})
                     (conj acc holder)))
                 [] segments)]
      (.set (.-scale root) 0.2 0.2)
      {:root root :joints joints :version (:body-version c) :conts conts})))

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

(defn- move-creatures! [w t {:keys [cx cy]}]
  (let [{:keys [creatures]} @!pixi]
    (doseq [c (:creatures w)]
      (when-let [{:keys [^js root joints]} (get creatures (:id c))]
        (let [grow (min 1.0 (+ 0.25 (/ (:age c) 90)))
              ;; fade out at the end of life or when starving
              left (- (:max-age c) (:age c))
              fade (min 1.0 (/ left 120) (+ 0.35 (/ (:energy c) 4)))
              glow (/ (:glow c) 9)]
          (.set (.-position root) (near cx (:x c) (:w w)) (near cy (:y c) (:h w)))
          (set! (.-rotation root) (:heading c))
          (.set (.-scale root) grow grow)
          (set! (.-alpha root) (max 0.15 (* fade (+ 0.8 (* 0.2 glow)))))
          (dotimes [i (.-length joints)]
            (let [^js j (aget joints i)
                  ^js holder (.-c j)]
              (set! (.-rotation holder)
                    (+ (.-base j) (* (.-amp j) (js/Math.sin (+ (* t 2.2) (.-phase j)))))))))))))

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

(defn reset-creatures!
  "Forget every creature drawing (for a new soup)."
  []
  (doseq [[_ d] (:creatures @!pixi)]
    (.destroy ^js (:root d) #js {:children true}))
  (swap! !pixi assoc :creatures {} :motes nil :area nil :synced nil)
  (when-let [^js layer (get-in @!pixi [:layers :motes])]
    (.removeChildren layer)))
