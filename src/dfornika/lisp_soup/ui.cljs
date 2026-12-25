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

(defn- tap!
  "Select the creature under a tap, or clear the selection."
  [^js el ^js e]
  (when-let [w @state/!world]
    (let [rect (.getBoundingClientRect el)
          sx   (- (.-clientX e) (.-left rect))
          sy   (- (.-clientY e) (.-top rect))]
      (when-let [{:keys [x y scale]} (render/screen->world w sx sy)]
        (state/select! (:id (world/pick w x y (/ 22 scale))))))))

(defn- stage []
  (let [!el (atom nil)
        !down (atom nil)]
    (r/create-class
     {:display-name "stage"
      :component-did-mount (fn [] (render/attach! @!el))
      :component-will-unmount (fn [] (render/detach!))
      :reagent-render
      (fn []
        [:div.stage
         {:ref (fn [el] (reset! !el el))
          ;; a tap is a press and release close together; anything else
          ;; is ignored, so scrolling the page on a phone doesn't select
          :on-pointer-down (fn [e] (reset! !down [(.-clientX e) (.-clientY e) (js/Date.now)]))
          :on-pointer-up   (fn [e]
                             (when-let [[x y t] @!down]
                               (when (and (< (js/Math.hypot (- (.-clientX e) x) (- (.-clientY e) y)) 12)
                                          (< (- (js/Date.now) t) 600))
                                 (tap! @!el e)))
                             (reset! !down nil))}])})))

;; ---------------------------------------------------------------------
;; Buttons

(def speeds [0.5 1 2 4])

(defn- speed-label [s] (if (< s 1) "½×" (str s "×")))

(defn- toolbar []
  (let [{:keys [running? speed panel?]} @state/app]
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
                             (state/new-soup! w h)))
               :title "Start a new soup from a new seed"}
      "New soup"]
     [:button {:on-click #(swap! state/app update :panel? not)
               :class (when panel? "on")}
      "Code"]]))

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
                      program parent-program hue]} creature]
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
            (when (pos? plasmids) [:span plasmids " plasmids in"])]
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
    [:code "^{:hue :len :curve :stiff :width}"]
    " sets how that segment looks; the code decides what it does. Children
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
