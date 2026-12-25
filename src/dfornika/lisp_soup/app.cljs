(ns dfornika.lisp-soup.app
  (:require [reagent.dom.client :as rdomc]
            [dfornika.lisp-soup.chem :as chem]
            [dfornika.lisp-soup.render :as render]
            [dfornika.lisp-soup.sound :as sound]
            [dfornika.lisp-soup.state :as state]
            [dfornika.lisp-soup.ui :as ui]))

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
  "Keep the picked particle centred; stop following when it's gone."
  [w ^js ticker]
  (let [{:keys [follow? picked]} @state/app
        k (- 1 (js/Math.exp (* -6 (/ (or (.-deltaMS ticker) 16) 1000))))]
    (when follow?
      (if (and picked (< picked (:n w)))
        (render/follow! w (aget (:x w) picked) (aget (:y w) picked) k)
        (swap! state/app assoc :follow? false)))))

(defn tick!
  "One animation frame: advance the soup, then draw it."
  [ticker]
  ;; the soup starts once the canvas has a size, shaped like it
  (when-not @state/!chem
    (when-let [[w h] (render/canvas-size)]
      (state/new-soup! (:seed @state/app) w h)))
  (let [{:keys [running? speed picked sound? bonds glow? membranes?]} @state/app
        steps (if (and running? @state/!chem) (steps-this-frame speed) 0)]
    (when (pos? steps)
      (swap! state/!chem chem/run steps))
    (when-let [w @state/!chem]
      (follow! w ticker)
      (let [frames (/ (or (.-deltaMS ticker) 16.7) 16.7)
            fresh  (render/draw! w steps picked frames bonds glow? membranes? @state/!highlight
                                 (:colour-by @state/app))]
        (when sound? (sound/crackle! fresh))))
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
