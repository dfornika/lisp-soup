(ns dfornika.lisp-soup.ui
  "The page: the soup filling the screen, a few buttons over it, and a
  panel that shows the code of the creature you tap."
  (:require [reagent.core :as r]
            [dfornika.lisp-soup.lang :as lang]
            [dfornika.lisp-soup.palette :as palette]
            [dfornika.lisp-soup.render :as render]
            [dfornika.lisp-soup.state :as state]
            [dfornika.lisp-soup.world :as world]))

;; ---------------------------------------------------------------------
;; The soup

(defn- local
  "A pointer event's position on the canvas element."
  [^js el ^js e]
  (let [rect (.getBoundingClientRect el)]
    [(- (.-clientX e) (.-left rect)) (- (.-clientY e) (.-top rect))]))

(defn- tap!
  "Select the creature under a tap, or clear the selection."
  [sx sy]
  (when-let [w @state/!world]
    (when-let [{:keys [x y scale]} (render/screen->world w sx sy)]
      (state/select! (:id (world/pick w x y (/ 22 scale)))))))

(defn- pinch-shape [pts]
  (let [[[ax ay] [bx by]] (vals pts)]
    {:d (js/Math.hypot (- bx ax) (- by ay))
     :mx (/ (+ ax bx) 2) :my (/ (+ ay by) 2)}))

(defn- stage
  "The canvas. A tap selects a creature; dragging pans; two fingers pinch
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
                   (when-let [w @state/!world]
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
                      w @state/!world]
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
  (let [{:keys [running? speed panel? selected follow?]} @state/app]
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
                             (render/reset-creatures!)
                             (render/reset-view!)
                             (swap! state/app assoc :zoomed? false)
                             (state/new-soup! w h)))
               :title "Start a new soup from a new seed"}
      "New soup"]
     [:button {:on-click #(swap! state/app update :panel? not)
               :class (when panel? "on")}
      "Code"]
     (when selected
       [:button {:on-click #(swap! state/app update :follow? not)
                 :class (when follow? "on")
                 :title "Keep the selected creature in the middle of the view"}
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

(defn- swatch [hue]
  [:span.swatch {:style {:background (palette/css (palette/hsl->rgb hue 0.62 0.52))}}])

(defn- creature-view []
  (let [show-parent? (r/atom false)]
    (fn []
      (when-let [{:keys [creature alive?]} @state/inspected]
        (let [{:keys [id name lineage generation age energy nodes children plasmids
                      bites bitten program parent-program hue]} creature]
          [:div.creature
           [:h3 [swatch hue] (str name " #" id)
            (when-not alive? [:span.dead " (gone)"])]
           [:div.facts
            [:span "generation " generation]
            [:span "line #" lineage]
            [:span "age " (fmt (/ age 60) 0) " s"]
            [:span "energy " (fmt energy 1)]
            [:span nodes " nodes"]
            [:span children " children"]
            (when (pos? plasmids) [:span plasmids " plasmids in"])
            (when (pos? bites) [:span bites " bites"])
            (when (pos? bitten) [:span "bitten " bitten "×"])]
           [code-view program]
           (when parent-program
             [:div
              [:button.link {:on-click #(swap! show-parent? not)}
               (if @show-parent? "Hide its parent's code" "Show its parent's code")]
              (when @show-parent?
                [:div.parent [code-view parent-program]])])])))))

(defn- help []
  [:div.help
   [:p "Every creature is a little Lisp program. Each list in its code is one
        segment of its body, joined to the next by a bolt. Metadata on a list "
    [:code "^{:hue :len :curve :stiff :width :head}"]
    " sets how that segment looks (a :head of 0.5 or more grows a head at a
    limb's end); the code decides what it does. Children
    copy their parent's code with small mistakes, and "
    [:code "(share)"] " passes a bit of metadata, a plasmid, to a neighbour."]
   [:p "Tap a creature to read its code."]
   [:dl.ops
    (for [op (sort-by (juxt #({:act 0 :sense 1 :control 2 :math 3} (lang/kind-of %)) str)
                      lang/op-names)
          :let [{:keys [kind doc]} (lang/ops op)]
          :when doc]
      ^{:key (str op)}
      [:<> [:dt {:class (name kind)} (str op)] [:dd doc]])]])

(defn- stats-line []
  (when-let [{:keys [population generation births shares tick lineages]} @state/stats]
    [:div.stats
     [:span population " alive"]
     [:span "gen " generation]
     [:span births " born"]
     [:span lineages " lines"]
     [:span shares " plasmids passed"]
     [:span (fmt (/ tick 60) 0) " s"]]))

(defn- panel []
  [:div.panel
   [:div.panel-head
    [stats-line]
    [:button.close {:on-click #(swap! state/app assoc :panel? false)} "×"]]
   (if (:selected @state/app)
     [creature-view]
     [help])
   [:div.seed "seed " (:seed @state/app)]])

(defn app []
  [:div.layout {:class (when (:panel? @state/app) "with-panel")}
   [:div.stage-wrap
    [stage]
    [toolbar]]
   (when (:panel? @state/app)
     [panel])])
