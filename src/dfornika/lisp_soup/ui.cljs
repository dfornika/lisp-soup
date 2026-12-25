(ns dfornika.lisp-soup.ui
  "The page: the soup filling the screen, a few buttons over it, and a
  panel with the sliders and the code of the cluster you tap."
  (:require [reagent.core :as r]
            [cljs.reader :as reader]
            [dfornika.lisp-soup.chem :as chem]
            [dfornika.lisp-soup.lang :as lang]
            [dfornika.lisp-soup.render :as render]
            [dfornika.lisp-soup.sound :as sound]
            [dfornika.lisp-soup.state :as state]))

;; ---------------------------------------------------------------------
;; The soup

(defn- local
  "A pointer event's position on the canvas element."
  [^js el ^js e]
  (let [rect (.getBoundingClientRect el)]
    [(- (.-clientX e) (.-left rect)) (- (.-clientY e) (.-top rect))]))

(defn- tap!
  "Pick the cluster under a tap, or clear the pick; when stirring, send
  a ring out from it instead."
  [sx sy]
  (when-let [w (state/soup)]
    (when-let [{:keys [x y scale]} (render/screen->world w sx sy)]
      (if (= :stir (:mode @state/app))
        (state/poke! x y)
        (state/pick-particle! (chem/pick w x y (/ 16 scale)))))))

(defn- stir-drag!
  "Push the water along a finger's move from (px, py) to (x, y) on
  screen: a few pushes spaced along the way, each as strong as the
  finger is fast, within reason."
  [w px py x y]
  (when-let [{x1 :x y1 :y scale :scale} (render/screen->world w x y)]
    (let [dx (/ (- x px) scale) dy (/ (- y py) scale)
          dist (js/Math.hypot dx dy)
          k (js/Math.max 1 (js/Math.ceil (/ dist 20)))
          k (:stir-strength @state/app 1.0)
          gain (* 0.35 k) cap (* 3.0 k)
          clamp #(js/Math.max (- cap) (js/Math.min cap %))
          fx (clamp (/ (* gain dx) (js/Math.sqrt k)))
          fy (clamp (/ (* gain dy) (js/Math.sqrt k)))]
      (dotimes [i k]
        (let [t (/ (inc i) k)]
          (state/stir! (- x1 (* (- 1 t) dx)) (- y1 (* (- 1 t) dy)) fx fy))))))

(defn- pinch-shape [pts]
  (let [[[ax ay] [bx by]] (vals pts)]
    {:d (js/Math.hypot (- bx ax) (- by ay))
     :mx (/ (+ ax bx) 2) :my (/ (+ ay by) 2)}))

(defn- stage
  "The canvas. A tap picks a cluster and dragging pans, or when stirring
  a drag pushes the water and a tap sends out a ring; two fingers pinch
  to zoom (and pan with their midpoint); the mouse wheel zooms around the
  pointer."
  []
  (let [!el    (atom nil)
        ;; pointers down: id -> [x y]
        !down  (atom {})
        ;; the gesture so far: {:start [x y] :t ms :moved? bool :pinch {...}}
        !g     (atom nil)
        on-wheel (fn [^js e]
                   (.preventDefault e)
                   (when-let [w (state/soup)]
                     (let [[sx sy] (local @!el e)
                           ;; line-based wheels report small numbers
                           dy (* (.-deltaY e) (if (= 1 (.-deltaMode e)) 30 1))]
                       (render/zoom-at! w sx sy (js/Math.exp (* -0.0015 dy)))
                       (swap! state/app assoc :zoomed? (render/zoomed?)))))]
    (r/create-class
     {:display-name "stage"
      :component-did-mount
      (fn []
        (render/attach! @!el)
        ;; a non-passive listener, so the page doesn't scroll as well
        (.addEventListener @!el "wheel" on-wheel #js {:passive false}))
      :component-will-unmount
      (fn []
        (.removeEventListener @!el "wheel" on-wheel)
        (render/detach!))
      :reagent-render
      (fn []
        [:div.stage
         {:ref (fn [el] (reset! !el el))
          :on-pointer-down
          (fn [^js e]
            (let [p (local @!el e)]
              (.setPointerCapture @!el (.-pointerId e))
              (swap! !down assoc (.-pointerId e) p)
              (case (count @!down)
                1 (reset! !g {:start p :t (js/Date.now) :moved? false})
                2 (swap! !g assoc :moved? true :pinch (pinch-shape @!down))
                nil)))
          :on-pointer-move
          (fn [^js e]
            (let [id (.-pointerId e)]
              (when-let [[px py] (get @!down id)]
                (let [[x y :as p] (local @!el e)
                      w (state/soup)]
                  (swap! !down assoc id p)
                  (when w
                    (if (= 2 (count @!down))
                      ;; pinch: zoom by the change in spread, pan with the midpoint
                      (let [{:keys [d mx my] :as now} (pinch-shape @!down)
                            {d0 :d mx0 :mx my0 :my} (:pinch @!g)]
                        (when (and d0 (pos? d0))
                          (render/zoom-at! w mx my (/ d d0))
                          (render/pan! w (- mx mx0) (- my my0))
                          (swap! state/app assoc :follow? false))
                        (swap! !g assoc :pinch now))
                      (let [[sx sy] (:start @!g)]
                        (when (or (:moved? @!g)
                                  (> (js/Math.hypot (- x sx) (- y sy)) 8))
                          (swap! !g assoc :moved? true)
                          (if (= :stir (:mode @state/app))
                            (stir-drag! w px py x y)
                            (do
                              ;; dragging takes the view back from the follow
                              (swap! state/app assoc :follow? false)
                              (render/pan! w (- x px) (- y py)))))))
                    (swap! state/app assoc :zoomed? (render/zoomed?)))))))
          :on-pointer-up
          (fn [^js e]
            (let [id (.-pointerId e)
                  g  @!g]
              (when (and (= 1 (count @!down)) g (not (:moved? g))
                         (< (- (js/Date.now) (:t g)) 600))
                (apply tap! (local @!el e)))
              (swap! !down dissoc id)
              (when (empty? @!down) (reset! !g nil))
              ;; one finger left after a pinch: carry on as a pan
              (when (= 1 (count @!down))
                (swap! !g assoc :pinch nil))))
          :on-pointer-cancel
          (fn [^js e]
            (swap! !down dissoc (.-pointerId e))
            (when (empty? @!down) (reset! !g nil)))}])})))

;; ---------------------------------------------------------------------
;; Buttons

(def speeds [0.5 1 2 4])

(defn- speed-label [s] (if (< s 1) "½×" (str s "×")))

(defn- toolbar []
  (let [{:keys [running? speed panel? picked follow?]} @state/app]
    [:div.toolbar
     [:span.title "lisp-soup"]
     [:button {:on-click #(swap! state/app update :running? not)
               :title (if running? "Pause" "Play")}
      (if running? "Pause" "Play")]
     [:button {:on-click (fn []
                           (let [i (.indexOf (clj->js speeds) speed)]
                             (swap! state/app assoc :speed (nth speeds (mod (inc i) (count speeds))))))
               :title "Speed"}
      (speed-label speed)]
     [:button {:on-click (fn []
                           (when-let [[w h] (render/canvas-size)]
                             (render/forget!)
                             (render/reset-view!)
                             (swap! state/app assoc :zoomed? false)
                             (state/new-soup! w h)))
               :title "Start a new soup from a new seed"}
      "New soup"]
     [:button {:on-click #(swap! state/app update :panel? not)
               :class (when panel? "on")}
      "Tune"]
     [:button {:on-click state/new-table! :title "A new random table of who pulls and pushes whom"}
      "New forces"]
     [:button {:on-click state/new-reactions! :title "A new random table of reactions"}
      "New reactions"]
     [:button {:on-click (fn []
                           (swap! state/app update :tree? not)
                           (when-not (:tree? @state/app) (state/pick-birth! nil)))
               :class (when (:tree? @state/app) "on")
               :title "The family tree of every cell that's copied"}
      "Tree"]
     [:button {:on-click #(swap! state/app update :colour-by {:lineage :phenotype :phenotype :lineage})
               :class (when (= :phenotype (:colour-by @state/app)) "on")
               :title "Colour cells by family, or by what they are: hunters red, shells pale blue, venom green, plain grey"}
      (if (= :phenotype (:colour-by @state/app)) "Colour: traits" "Colour: family")]
     [:button {:on-click (fn [] (swap! state/app update :race? not) (state/refresh!))
               :class (when (:race? @state/app) "on")
               :title "The arms race: hunters' fang and tolerance against everyone else's shell and venom"}
      "Race"]
     [:button {:on-click #(swap! state/app update :mode {:select :stir :stir :select})
               :class (when (= :stir (:mode @state/app)) "on")
               :title "Stir: drag to push the water, tap to send out a ripple"}
      "Stir"]
     (when (render/membranes-available?)
       [:button {:on-click #(swap! state/app update :membranes? not)
                 :class (when (:membranes? @state/app) "on")
                 :title "Draw each cluster as a cell with an opal-like rim"}
        "Cells"])
     [:button {:on-click #(swap! state/app update :glow? not)
               :class (when (:glow? @state/app) "on")
               :title "A soft glow round every particle"}
      "Glow"]
     [:button {:on-click #(swap! state/app update :bonds {:lines :faint :faint :hidden :hidden :lines})
               :title "How the bonds between particles are drawn"}
      (case (:bonds @state/app) :faint "Bonds faint" :hidden "Bonds hidden" "Bonds")]
     [:button {:on-click (fn []
                           (let [on? (not (:sound? @state/app))]
                             (if on? (sound/enable! (:volume @state/app)) (sound/disable!))
                             (swap! state/app assoc :sound? on?)))
               :class (when (:sound? @state/app) "on")
               :title "The crackle of reactions"}
      (if (:sound? @state/app) "Sound on" "Sound off")]
     (when picked
       [:button {:on-click #(swap! state/app update :follow? not)
                 :class (when follow? "on")
                 :title "Keep the selection in the middle of the view"}
        "Follow"])
     (when (:zoomed? @state/app)
       [:button {:on-click (fn [] (render/reset-view!) (swap! state/app assoc :zoomed? false))
                 :title "Zoom back out to the whole soup"}
        "Fit"])]))

;; ---------------------------------------------------------------------
;; The family tree

(defn- lineage-css
  "A lineage's colour, as the cells are drawn in it, at alpha `a`."
  [l a]
  (str "hsla(" (js/Math.round (* 360 (mod (* 0.618034 l) 1.0))) ",60%,64%," a ")"))

(def ^:private tree-pad {:left 8 :right 14 :top 8 :bottom 20})

(defn- tree-scales
  "Functions from tick to x and row to y on a canvas `w` by `h`."
  [{:keys [rows t0 t1]} w h]
  (let [{:keys [left right top bottom]} tree-pad]
    [(fn [t] (+ left (* (- w left right) (/ (- t t0) (max 1 (- t1 t0))))))
     (fn [y] (+ top (* (- h top bottom) (if (> rows 1) (/ y (dec rows)) 0.5))))]))

(defn- life-end
  "Where a birth's line ends: now if it's living, else when it was last
  seen gone (or its birth, if it never was)."
  [{:keys [t1 births]} {:keys [id live? x]}]
  (if live? t1 (or (:died (get births id)) x)))

(defn- draw-tree!
  [^js canvas {:keys [nodes rows t0 t1 births fade] :as snap} highlight own]
  (let [dpr (or js/window.devicePixelRatio 1)
        ^js box (.-parentNode canvas)
        w (.-clientWidth box)
        ;; at least three pixels a row: a big tree scrolls
        h (max (.-clientHeight box) (+ 28 (* 3 rows)))]
    (set! (.. canvas -style -height) (str h "px"))
    (when (and (pos? w) (pos? h))
      (set! (.-width canvas) (js/Math.round (* dpr w)))
      (set! (.-height canvas) (js/Math.round (* dpr h)))
      (let [^js g (.getContext canvas "2d")
            [sx sy] (tree-scales snap w h)
            row-h (/ (- h (:top tree-pad) (:bottom tree-pad)) (max 1 rows))
            lw (max 0.6 (min 2.2 (* 0.7 row-h)))]
        (.setTransform g dpr 0 0 dpr 0 0)
        (.clearRect g 0 0 w h)
        (set! (.-lineCap g) "round")
        ;; faded first, so the living lines are drawn over them
        (doseq [{:keys [id x y lin parent below?] :as node}
                (sort-by (fn [n] [(boolean (contains? highlight (:id n))) (:below? n)]) (vals nodes))]
          (let [lit? (contains? highlight id)
                died (:died (get births id))
                a (cond lit? 1
                        below? 0.95
                        :else (max 0.12 (* 0.7 (- 1 (/ (- t1 (or died t1)) (max 1 fade))))))
                yy (sy y)]
            (set! (.-strokeStyle g) (if lit? "rgba(255,255,255,0.95)" (lineage-css lin a)))
            (set! (.-lineWidth g) (if lit? (+ lw 0.6) lw))
            (.beginPath g)
            (if-let [p (get nodes parent)]
              (do (.moveTo g (sx x) (sy (:y p))) (.lineTo g (sx x) yy))
              (.moveTo g (sx x) yy))
            (.lineTo g (sx (life-end snap node)) yy)
            (.stroke g)))
        ;; living tips, and a ring on the cluster picked in the soup
        (doseq [{:keys [id y lin live?]} (vals nodes)
                :when live?]
          (set! (.-fillStyle g) (if (contains? highlight id) "#fff" (lineage-css lin 1)))
          (.beginPath g)
          (.arc g (sx t1) (sy y) (max 1.4 (min 3 (* 0.9 row-h))) 0 (* 2 js/Math.PI))
          (.fill g))
        (when-let [{:keys [x y] :as n} (get nodes own)]
          (set! (.-strokeStyle g) "#fff")
          (set! (.-lineWidth g) 1.2)
          (.beginPath g)
          (.arc g (sx (life-end snap n)) (sy y) 5 0 (* 2 js/Math.PI))
          (.stroke g))
        ;; the time axis
        (set! (.-fillStyle g) "#6d7290")
        (set! (.-font g) "10.5px ui-sans-serif, system-ui, sans-serif")
        (set! (.-textAlign g) "left")
        (.fillText g (str (js/Math.round (/ t0 60)) " s") (:left tree-pad) (- h 6))
        (set! (.-textAlign g) "right")
        (.fillText g "now" (- w (:right tree-pad)) (- h 6))))))

(defn- tree-hit
  "The birth whose line passes near (px, py) on the canvas, if any."
  [{:keys [nodes] :as snap} w h px py]
  (let [[sx sy] (tree-scales snap w h)]
    (->> (vals nodes)
         (keep (fn [n]
                 (let [x0 (sx (:x n)) x1 (sx (life-end snap n)) dy (js/Math.abs (- py (sy (:y n))))]
                   (when (and (< dy 9) (<= (- x0 8) px (+ x1 8)))
                     [dy (:id n)]))))
         (sort)
         first
         second)))

(defn- download! [name text]
  (let [url (js/URL.createObjectURL (js/Blob. #js [text] #js {:type "text/plain"}))
        ^js a (js/document.createElement "a")]
    (set! (.-href a) url)
    (set! (.-download a) name)
    (js/document.body.appendChild a)
    (.click a)
    (.remove a)
    (js/setTimeout #(js/URL.revokeObjectURL url) 1000)))

(defn- tree-widget
  "A floating panel with the soup's family tree: time runs left to right,
  each line is one cell from its birth to now (or to when it was last
  seen), and copies branch off their parents' lines. Tap a line to light
  up that cell's family in the soup."
  []
  (let [!canvas (atom nil)
        !copied (r/atom false)
        redraw! (fn []
                  (when-let [c @!canvas]
                    (when-let [snap @state/tree-snap]
                      (draw-tree! c snap @state/!highlight (:birth @state/chem-picked)))))]
    (r/create-class
     {:display-name "tree-widget"
      :component-did-mount (fn [] (state/refresh!) (redraw!))
      :component-did-update (fn [] (redraw!))
      :reagent-render
      (fn []
        (let [{:keys [nodes rows]} @state/tree-snap
              _ (:tree-pick @state/app)
              _ @state/chem-picked
              living (count (filter :live? (vals nodes)))
              pick (:tree-pick @state/app)]
          [:div.tree-widget
           [:div.tree-head
            [:span.name "Family tree"]
            [:span.facts (str living " living, " (count nodes) " in the tree")]
            [:button.link {:title "Download the tree as Newick (branch lengths in ticks, 60 a second)"
                           :on-click (fn []
                                       (when-let [nw (state/newick)]
                                         (download! (str "lisp-soup-" (:seed @state/app) "-t"
                                                         (:tick (state/soup)) ".nwk")
                                                    nw)))}
             "Newick"]
            (when (exists? js/navigator.clipboard)
              [:button.link {:title "Copy the tree as Newick"
                             :on-click (fn []
                                         (when-let [nw (state/newick)]
                                           (-> (.writeText js/navigator.clipboard nw)
                                               (.then (fn []
                                                        (reset! !copied true)
                                                        (js/setTimeout #(reset! !copied false) 1500))))))}
               (if @!copied "Copied" "Copy")])
            [:button.close {:on-click #(do (swap! state/app assoc :tree? false) (state/pick-birth! nil))} "×"]]
           [:div.tree-box
           [:canvas.tree
            {:ref (fn [el] (reset! !canvas el))
             :on-click (fn [^js e]
                         (when-let [snap @state/tree-snap]
                           (let [^js c @!canvas
                                 rect (.getBoundingClientRect c)
                                 id (tree-hit snap (.-width rect) (.-height rect)
                                              (- (.-clientX e) (.-left rect)) (- (.-clientY e) (.-top rect)))]
                             (state/pick-birth! (when (not= id pick) id))
                             (redraw!))))}]]
           [:div.tree-foot
            (if pick
              (let [{:keys [lin gen]} (get-in @state/tree-snap [:births pick])
                    lit (count @state/!highlight)]
                [:span (str "Lineage " lin (when (number? gen) (str ", generation " gen)) ": " lit
                            (if (= 1 lit) " cell in its family" " cells in its family")
                            ", lit up in the soup. Tap again to clear.")])
              [:span (if (pos? rows)
                       "Tap a line to light up that cell and its descendants."
                       "Births will show here as cells copy.")])]]))})))

;; ---------------------------------------------------------------------
;; The arms race

(def ^:private race-series
  ;; [index in a sample, label, colour]
  [[3 "fang" "#ff5a4a"] [4 "tough" "#ffb04a"] [5 "shell" "#dfe6f2"] [6 "venom" "#b6ff3a"]])

(defn- race-widget
  "A small chart of the arms race over time: hunters' average fang and
  venom tolerance against everyone else's average shell and venom,
  sampled every second of soup time, and below it how many cells are
  hunters, shelled or venomous."
  []
  (let [race @state/race-snap
        w 320 h 110 pad 4
        top (max 0.1 (* 1.15 (reduce max 0 (for [s race [k] race-series] (nth s k)))))
        m (count race)
        x (fn [i] (+ pad (* (- w pad pad) (/ i (max 1 (dec m))))))
        y (fn [v] (- h pad (* (- h pad pad) (/ v top))))
        [_ nh np] (peek race)
        ;; phenotype counts: [index, label, colour]
        counts [[1 "hunters" "#ff5a4a"] [8 "shelled" "#99ccff"] [9 "venomous" "#b6ff3a"]]
        ctop (max 1 (reduce max 0 (for [s race [k] counts] (nth s k 0))))
        cy (fn [v] (- 60 pad (* (- 60 pad pad) (/ v ctop))))]
    [:div.race-widget
     [:div.tree-head
      [:span.name "Arms race"]
      [:span.facts (if (seq race) (str nh " hunter cells, " np " others") "")]
      [:button.close {:on-click #(swap! state/app assoc :race? false)} "×"]]
     (if (< m 2)
       [:div.tree-foot "The race is drawn once the soup has run a few seconds."]
       [:svg.race {:view-box (str "0 0 " w " " h) :preserve-aspect-ratio "none"}
        [:line {:x1 pad :x2 (- w pad) :y1 (y 0) :y2 (y 0) :stroke "#2a2d45" :stroke-width 1}]
        (for [[k label colour] race-series]
          ^{:key label}
          [:polyline {:fill "none" :stroke colour :stroke-width 1.6 :stroke-linejoin "round"
                      :vector-effect "non-scaling-stroke"
                      :points (apply str (interpose " " (map-indexed (fn [i s] (str (x i) "," (y (nth s k)))) race)))}])])
     (when (>= m 2)
       [:svg.race-counts {:view-box (str "0 0 " w " 60") :preserve-aspect-ratio "none"}
        (for [[k label colour] counts]
          ^{:key label}
          [:polyline {:fill "none" :stroke colour :stroke-width 1.4 :stroke-dasharray "3 2"
                      :vector-effect "non-scaling-stroke"
                      :points (apply str (interpose " " (map-indexed (fn [i s] (str (x i) "," (cy (nth s k 0)))) race)))}])])
     (when (>= m 2)
       [:div.race-legend
        (for [[k label colour] counts]
          ^{:key label}
          [:span [:i {:style {:background colour}}] (nth (peek race) k 0) " " label])
        [:span.muted "cells, dashed"]])
     [:div.race-legend
      (for [[k label colour] race-series]
        ^{:key label}
        [:span [:i {:style {:background colour}}] label " "
         (when (seq race) (.toFixed (js/Number. (nth (peek race) k)) 2))])
      [:span.muted (str "top " (.toFixed (js/Number. top) 2))]]]))

;; ---------------------------------------------------------------------
;; The panel

(defn- code-view [program]
  (into [:pre.code]
        (for [[i line] (map-indexed vector (lang/code-lines program 34))]
          (into [:div.line {:key i}]
                (for [[j [kind text]] (map-indexed vector line)]
                  [:span {:key j :class (name kind)} text])))))

(defn- fmt [x digits]
  (.toFixed (js/Number. x) digits))

;; ---------------------------------------------------------------------
;; The chemistry panel

(defn- slider
  "A labelled slider for the chemistry rule at `path`. With a `curve`
  above 1 the slider tapers: its value goes as the handle's position to
  that power, so the low end has room for fine changes."
  ([label path lo hi step] (slider label path lo hi step 1))
  ([label path lo hi step curve]
   (let [v (or (get-in @state/chem-rules path) lo)
         span (- hi lo)
         ->pos (fn [v] (js/Math.pow (/ (- v lo) span) (/ 1 curve)))
         ->val (fn [p] (+ lo (* span (js/Math.pow p curve))))]
     [:label.slider
      [:span.name label]
      (if (== curve 1)
        [:input {:type "range" :min lo :max hi :step step :value v
                 :on-change #(state/set-chem-rule! path (js/parseFloat (.. % -target -value)))}]
        [:input {:type "range" :min 0 :max 1 :step 0.002 :value (->pos v)
                 :on-change #(let [x (->val (js/parseFloat (.. % -target -value)))]
                               ;; to the slider's own step, so the value reads cleanly
                               (state/set-chem-rule! path (* step (js/Math.round (/ x step)))))}])
      [:span.value (fmt v (if (< step 0.01) 3 (if (< step 1) 2 0)))]])))

(defn- edn-editor
  "A fold-out editor for the rule at `key` as EDN."
  [key what check]
  (let [open? (r/atom false)
        text  (r/atom nil)
        err   (r/atom nil)]
    (fn []
      [:div.table-editor
       [:button.link {:on-click (fn []
                                  (when-not @open?
                                    (reset! text (pr-str (get @state/chem-rules key)))
                                    (reset! err nil))
                                  (swap! open? not))}
        (if @open? (str "Hide the " what) (str "Edit the " what " as EDN"))]
       (when @open?
         [:div
          [:textarea {:value @text :rows 10 :spell-check false
                      :on-change #(reset! text (.. % -target -value))}]
          [:div.row
           [:button {:on-click (fn []
                                 (try
                                   (let [t (reader/read-string @text)]
                                     (if-let [problem (check t)]
                                       (reset! err problem)
                                       (do (state/set-chem-rule! [key] t) (reset! err nil))))
                                   (catch :default e (reset! err (str "Couldn't read it: " (.-message e))))))}
            "Apply"]
           [:button {:on-click #(reset! text (pr-str (get @state/chem-rules key)))} "Reset"]]
          (when @err [:div.err @err])])])))

(defn- chem-tune []
  [:div.tune
   [slider "Pull and push" [:forces :strength] 0 3 0.05]
   [slider "Reach" [:forces :r-max] 20 120 1]
   [slider "Bond strength" [:bonds :snap] 1.2 6 0.1]
   [slider "Springiness" [:bonds :give] 0 1 0.05]
   [slider "Shape" [:bonds :bend] 0 0.08 0.005]
   [slider "Current" [:water :current] 0 3 0.05]
   [slider "Reactions" [:react :rate] 0 3 0.005 2.5]
   [slider "Instability" [:react :unstable] 0 4 0.05]
   [:div.row
    [:button {:on-click state/new-table! :title "A new random table of who pulls whom"}
     "New forces"]
    [:button {:on-click state/new-reactions! :title "A new random table of reactions"}
     "New reactions"]]
   [:label.slider
    [:span.name "Stir strength"]
    [:input {:type "range" :min 0.5 :max 8 :step 0.25 :value (:stir-strength @state/app)
             :on-change #(swap! state/app assoc :stir-strength (js/parseFloat (.. % -target -value)))}]
    [:span.value (fmt (:stir-strength @state/app) 2)]]
   (when (:sound? @state/app)
     [:label.slider
      [:span.name "Volume"]
      [:input {:type "range" :min 0 :max 1 :step 0.05 :value (:volume @state/app)
               :on-change (fn [e]
                            (let [v (js/parseFloat (.. e -target -value))]
                              (swap! state/app assoc :volume v)
                              (sound/set-volume! v)))}]
      [:span.value (fmt (:volume @state/app) 2)]])
   (if-let [why (render/membranes-problem)]
     [:div.note (str "Cells are unavailable here: " why ".")]
     (when (render/membranes-available?)
       [:div.note "Cells are drawn with WebGL 2. "
        [:button.link {:on-click (fn []
                                   (let [raw? (not (:cells-raw? @state/app))]
                                     (swap! state/app assoc :cells-raw? raw? :membranes? true)
                                     (render/show-cells-raw! raw?)))}
         (if (:cells-raw? @state/app) "Back to outlines" "Show what they're made of")]]))
   [edn-editor :table "table" #(when-not (map? %) "That isn't a map.")]
   [edn-editor :reactions "reactions"
    #(when-not (and (vector? %) (every? (fn [r] (and (map? r) (= 2 (count (:when r))))) %))
       "That isn't a list of reactions like {:when [eat swim] :makes [glow swim] :burst 1.2}.")]])

(defn- chem-help []
  [:div.help
   [:p "Each particle carries one small piece of code, like "
    [:code "(swim 2)"] " or " [:code "(when)"]
    ". Its colour is its kind, from the symbol at its head, and kinds pull
    and push each other by a table, the way colours do in async-life."]
   [:p "Particles drawn to each other bond when they touch, if the one
    taking the other has room (a do holds four, if and when three, rep
    and maths two, actions one). Bonds stretch, and snap when pulled too
    far or now and then by themselves. A bonded cluster reads as a
    program."]
   [:p "Bonds are springs. Springiness softens all of them; each bond's
    own stiffness comes from the " [:code ":stiff"] " in its child's
    metadata (you'll see it in a cluster's code), so some bonds are stiff
    rods, drawn thick, and others floppy tethers, drawn thin, that
    stretch further before they snap."]
   [:p "Bonds also keep to angles. Each particle's " [:code ":angle"] "
    says how it likes to sit where it joins its parent, in steps of 30
    degrees (180 is straight on), and a particle's children spread evenly
    round it, so clusters grow into chains, zigzags, curls and branches
    rather than knots. Within a cluster the table hardly pulls, so the
    bonds and angles hold its shape. Shape sets how firmly the angles
    hold; copies can change a particle's angle a step at a time."]
   [:p "Every cluster runs its program, and each action happens at the
    particle that holds it: " [:code "swim"] " pushes it toward the
    cluster's head and sets it waving, " [:code "turn"] " leans it, "
    [:code "eat"] " turns the light where it sits (the warm patches) into
    energy, " [:code "glow"] " makes it shine and " [:code "stir"]
    " swirls the water. Swimming costs energy, which seeps along bonds.
    The water drags harder across a bond than along it, so a waving chain
    glides like an eel."]
   [:p "Some kinds react when they touch, by a random table of reactions
    for each soup, sometimes only with a third kind nearby. A reaction can
    change what the two particles are, snap their bonds, and throw out a
    burst that shoves everything near apart, sets the water rippling and
    heats it up. Hot particles jostle and react more readily, so one burst
    can set off more. The bigger a clump grows, the more strained it gets:
    its bonds let go and it reacts more easily, so big clumps tend to blow
    apart."]
   [:p "A cluster that runs " [:code "copy"] " builds a copy of itself, part
    by part, from particles nearby: it reaches for a loose particle of
    the kind the next part needs, draws it in and bonds it into place,
    paying energy for each. If none is loose it may take one off the end
    of another cluster. Copies aren't perfect: a wrong kind slips in, a
    part gets left out or an extra one added, numbers and stiffness
    drift. So clusters compete for parts, and families change as they
    go. While a copy grows it's held beside its parent, so the two look
    like one cell dividing; when it's done, the waist between them
    pinches shut and they drift apart. Each seed cluster starts a
    lineage, and a copy carries it on a generation further; tap a
    cluster to see its lineage and, for a recent copy, its parent's
    code."]
   [:p "A " [:code "bite"] " takes one piece of a neighbour of another
    lineage: a small cluster or a small branch whole, or just the tip of
    a big one, so size is armour. Most pieces are digested, falling apart
    into loose particles (a red snap) and feeding the biter; now and then
    an intact branch is grafted on whole, code and all (a green one)."]
   [:p "A " [:code "link"] " holds whole cells on long soft tethers, as a
    colony: each cell keeps its own membrane, a soft glow covers the
    colony, and energy flows along the tethers. A link of links makes a
    colony of colonies. When a copy is done, its daughter sometimes stays
    tethered to its parent by a new link, as often as the "
    [:code ":stay"] " on the program's root says; copies drift it, so
    colonies can evolve. Biting where a link holds a cell cuts the
    tether."]
   [:p "The arms race: every particle carries a fang, a shell, venom and
    toughness, and a cell has the average of its particles'. A bite lands more often the sharper the fang
    is than the shell; venom stings whoever eats it, unless they're
    tough. Every trait costs energy to keep, and copies drift them, so
    they rise when they're needed and fade when they're not. Shells show
    as pale, thick rims, fangs as red glows on bites, venom as an acid
    green glow. Colour: traits paints each cell by what it is instead of
    whose it is: hunters red, shelled cells blue, venomous cells green,
    plain ones grey, and blends between. Race charts it over time: the
    averages above, and below them, dashed, how many hunters, shelled
    and venomous cells there are."]
   [:p "Cells draws each cluster of three or more as one soft cell with
    an opal rim; a reaction makes nearby cells swell for a moment."]
   [:p "Tap a cluster to read its code."]])

(defn- chem-picked-view []
  (when-let [{:keys [size program lineage generation parent]} @state/chem-picked]
    [:div.creature
     [:h3 (str "A cluster of " size (if (= 1 size) " particle" " particles"))]
     (when (pos? lineage)
       [:div.family
        (str "Lineage " lineage
             (if (pos? generation)
               (str ", generation " generation)
               ", a founder"))])
     [code-view program]
     (when parent
       [:div
        [:h4 "Its parent"]
        [code-view parent]])]))

(defn- chem-stats-line []
  (when-let [{:keys [particles bonds clusters loose biggest formed broken reacted
                     copies bitten grafted lineages max-gen tick]} @state/chem-stats]
    [:div.stats
     [:span particles " particles"]
     [:span bonds " bonds"]
     [:span clusters " clusters"]
     [:span loose " loose"]
     [:span "biggest " biggest]
     [:span formed " formed"]
     [:span broken " broken"]
     [:span reacted " reactions"]
     [:span copies " copies"]
     (when (pos? bitten) [:span bitten " bitten"])
     (when (pos? grafted) [:span grafted " grafted"])
     [:span lineages " lineages"]
     (when (pos? max-gen) [:span "generation " max-gen])
     [:span (fmt (/ tick 60) 0) " s"]]))

(defn- panel []
  [:div.panel
   [:div.panel-head
    [chem-stats-line]
    [:button.close {:on-click #(swap! state/app assoc :panel? false)} "×"]]
   [chem-tune]
   (if (:picked @state/app) [chem-picked-view] [chem-help])
   [:div.seed "seed " (:seed @state/app)]])

(defn app []
  [:div.layout {:class (when (:panel? @state/app) "with-panel")}
   [:div.stage-wrap
    [stage]
    [toolbar]
    (when (:tree? @state/app) [tree-widget])
    (when (:race? @state/app) [race-widget])]
   (when (:panel? @state/app)
     [panel])])
