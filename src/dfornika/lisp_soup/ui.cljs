(ns dfornika.lisp-soup.ui
  "The page: the soup filling the screen, a few buttons over it, and a
  panel that shows the code of the creature you tap."
  (:require [reagent.core :as r]
            [cljs.reader :as reader]
            [dfornika.lisp-soup.chem :as chem]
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
  "Select the creature (or, in chemistry, the cluster) under a tap, or
  clear the selection."
  [sx sy]
  (when-let [w (state/soup)]
    (when-let [{:keys [x y scale]} (render/screen->world w sx sy)]
      (if (= :chem (:mode @state/app))
        (state/pick-particle! (chem/pick w x y (/ 16 scale)))
        (state/select! (:id (world/pick w x y (/ 22 scale))))))))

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

(defn- set-mode! [mode]
  (render/reset-view!)
  (swap! state/app assoc :mode mode :zoomed? false :follow? false)
  (state/refresh!))

(defn- toolbar []
  (let [{:keys [running? speed panel? selected picked follow? mode]} @state/app
        chem? (= mode :chem)]
    [:div.toolbar
     [:span.title "lisp-soup"]
     [:span.modes
      [:button {:class (when chem? "on") :on-click #(set-mode! :chem)
                :title "Particles of code that pull, push and bond"}
       "Chemistry"]
      [:button {:class (when-not chem? "on") :on-click #(set-mode! :creatures)
                :title "Creatures that run their code, copy and evolve"}
       "Creatures"]]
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
      (if chem? "Tune" "Code")]
     (when (if chem? picked selected)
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
    and maths two, actions one). Bonds stretch, and snap when pulled too far or now and
    then by themselves. A bonded cluster reads as a program. Nothing runs
    yet."]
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
  (let [chem? (= :chem (:mode @state/app))]
    [:div.panel
     [:div.panel-head
      (if chem? [chem-stats-line] [stats-line])
      [:button.close {:on-click #(swap! state/app assoc :panel? false)} "×"]]
     (if chem?
       [:div
        [chem-tune]
        (if (:picked @state/app) [chem-picked-view] [chem-help])]
       (if (:selected @state/app)
         [creature-view]
         [help]))
     [:div.seed "seed " (:seed @state/app)]]))

(defn app []
  [:div.layout {:class (when (:panel? @state/app) "with-panel")}
   [:div.stage-wrap
    [stage]
    [toolbar]]
   (when (:panel? @state/app)
     [panel])])
