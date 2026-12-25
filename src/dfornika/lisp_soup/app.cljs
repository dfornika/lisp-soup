(ns dfornika.lisp-soup.app
  (:require [reagent.dom.client :as rdomc]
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

(defn tick!
  "One animation frame: advance the soup, then draw it."
  [_ticker]
  ;; the soup starts once the canvas has a size, shaped like it
  (when-not @state/!world
    (when-let [[w h] (render/canvas-size)]
      (state/new-soup! (:seed @state/app) w h)))
  (let [{:keys [running? speed selected]} @state/app
        steps (if (and running? @state/!world) (steps-this-frame speed) 0)]
    (when (pos? steps)
      (swap! state/!world #(world/run % steps)))
    (when-let [w @state/!world]
      (render/draw! w steps selected))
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
