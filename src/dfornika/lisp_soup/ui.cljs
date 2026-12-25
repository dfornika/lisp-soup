(ns dfornika.lisp-soup.ui
  "The page: the soup filling the screen, a few buttons over it, and a
  panel with the sliders and the code of the cluster you tap."
  (:require [reagent.core :as r]
            [cljs.reader :as reader]
            [dfornika.lisp-soup.chem :as chem]
            [dfornika.lisp-soup.lang :as lang]
            [dfornika.lisp-soup.render :as render]
            [dfornika.lisp-soup.state :as state]))

;; ---------------------------------------------------------------------
;; The soup

(defn- local
  "A pointer event's position on the canvas element."
  [^js el ^js e]
  (let [rect (.getBoundingClientRect el)]
    [(- (.-clientX e) (.-left rect)) (- (.-clientY e) (.-top rect))]))

(defn- tap!
  "Pick the cluster under a tap, or clear the pick."
  [sx sy]
  (when-let [w (state/soup)]
    (when-let [{:keys [x y scale]} (render/screen->world w sx sy)]
      (state/pick-particle! (chem/pick w x y (/ 16 scale))))))

(defn- pinch-shape [pts]
  (let [[[ax ay] [bx by]] (vals pts)]
    {:d (js/Math.hypot (- bx ax) (- by ay))
     :mx (/ (+ ax bx) 2) :my (/ (+ ay by) 2)}))

(defn- stage
  "The canvas. A tap picks a cluster; dragging pans; two fingers pinch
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
                          ;; dragging takes the view back from the follow
                          (swap! state/app assoc :follow? false)
                          (render/pan! w (- x px) (- y py)))))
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
  "A labelled slider for the chemistry rule at `path`."
  [label path lo hi step]
  (let [v (get-in @state/chem-rules path)]
    [:label.slider
     [:span.name label]
     [:input {:type "range" :min lo :max hi :step step :value (or v lo)
              :on-change #(state/set-chem-rule! path (js/parseFloat (.. % -target -value)))}]
     [:span.value (fmt (or v 0) (if (< step 1) 2 0))]]))

(defn- table-editor []
  (let [open? (r/atom false)
        text  (r/atom nil)
        err   (r/atom nil)]
    (fn []
      [:div.table-editor
       [:button.link {:on-click (fn []
                                  (when-not @open?
                                    (reset! text (pr-str (:table @state/chem-rules)))
                                    (reset! err nil))
                                  (swap! open? not))}
        (if @open? "Hide the table" "Edit the table as EDN")]
       (when @open?
         [:div
          [:textarea {:value @text :rows 10 :spell-check false
                      :on-change #(reset! text (.. % -target -value))}]
          [:div.row
           [:button {:on-click (fn []
                                 (try
                                   (let [t (reader/read-string @text)]
                                     (if (map? t)
                                       (do (state/set-chem-rule! [:table] t) (reset! err nil))
                                       (reset! err "That isn't a map.")))
                                   (catch :default e (reset! err (str "Couldn't read it: " (.-message e))))))}
            "Apply"]
           [:button {:on-click #(reset! text (pr-str (:table @state/chem-rules)))} "Reset"]]
          (when @err [:div.err @err])])])))

(defn- chem-tune []
  [:div.tune
   [slider "Pull and push" [:forces :strength] 0 3 0.05]
   [slider "Reach" [:forces :r-max] 20 120 1]
   [slider "Bond strength" [:bonds :snap] 1.2 6 0.1]
   [slider "Current" [:water :current] 0 3 0.05]
   [:div.row
    [:button {:on-click state/new-table! :title "A new random table of who pulls whom"}
     "New table"]]
   [table-editor]])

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
   [:p "Every cluster runs its program, and each action happens at the
    particle that holds it: " [:code "swim"] " pushes it toward the
    cluster's head and sets it waving, " [:code "turn"] " leans it, "
    [:code "eat"] " turns the light where it sits (the warm patches) into
    energy, " [:code "glow"] " makes it shine and " [:code "stir"]
    " swirls the water. Swimming costs energy, which seeps along bonds.
    The water drags harder across a bond than along it, so a waving chain
    glides like an eel."]
   [:p "Tap a cluster to read its code."]])

(defn- chem-picked-view []
  (when-let [{:keys [size program]} @state/chem-picked]
    [:div.creature
     [:h3 (str "A cluster of " size (if (= 1 size) " particle" " particles"))]
     [code-view program]]))

(defn- chem-stats-line []
  (when-let [{:keys [particles bonds clusters loose biggest formed broken tick]} @state/chem-stats]
    [:div.stats
     [:span particles " particles"]
     [:span bonds " bonds"]
     [:span clusters " clusters"]
     [:span loose " loose"]
     [:span "biggest " biggest]
     [:span formed " formed"]
     [:span broken " broken"]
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
    [toolbar]]
   (when (:panel? @state/app)
     [panel])])
