(ns dfornika.lisp-soup.app
  (:require [reagent.dom.client :as rdomc]
            [dfornika.lisp-soup.chem :as chem]
            [dfornika.lisp-soup.render :as render]
            [dfornika.lisp-soup.state :as state]
            [dfornika.lisp-soup.ui :as ui]
            [dfornika.lisp-soup.world :as world]))

(defonce root (delay (rdomc/create-root (js/document.getElementById "app"))))

(defonce !frame (atom 0))

;; ticks owed when running at half speed
(defonce !debt (atom 0.0))

(defn- steps-this-frame [speed]
  (let [owed  (+ @!debt speed)
        steps (js/Math.floor owed)]
    (reset! !debt (- owed steps))
    steps))

(defn- follow!
  "Keep the followed creature (or picked particle) centred; stop
  following when it's gone."
  [w ^js ticker]
  (let [{:keys [follow? selected picked mode]} @state/app
        k (- 1 (js/Math.exp (* -6 (/ (or (.-deltaMS ticker) 16) 1000))))]
    (when follow?
      (if (= mode :chem)
        (if (and picked (< picked (:n w)))
          (render/follow! w (aget (:x w) picked) (aget (:y w) picked) k)
          (swap! state/app assoc :follow? false))
        (if-let [c (and selected (world/creature w selected))]
          (render/follow! w (:x c) (:y c) k)
          (swap! state/app assoc :follow? false))))))

(defn tick!
  "One animation frame: advance the soup on show, then draw it."
  [ticker]
  ;; the soups start once the canvas has a size, shaped like it
  (when-not @state/!world
    (when-let [[w h] (render/canvas-size)]
      (state/new-soup! (:seed @state/app) w h)))
  (let [{:keys [running? speed selected picked mode]} @state/app
        chem? (= mode :chem)
        !soup (if chem? state/!chem state/!world)
        steps (if (and running? @!soup) (steps-this-frame speed) 0)]
    (when (pos? steps)
      (swap! !soup #((if chem? chem/run world/run) % steps)))
    (when-let [w @!soup]
      (follow! w ticker)
      (if chem?
        (render/draw-chemistry! w steps picked)
        (render/draw! w steps selected)))
    (when (zero? (mod (swap! !frame inc) 15))
      (state/refresh!))))

(defn mount! []
  (rdomc/render @root [ui/app]))

(defn init []
  (state/init!)
  (render/create! (fn [ticker] (tick! ticker)))
  (mount!))

(defn ^:dev/after-load reload! []
  (mount!))
