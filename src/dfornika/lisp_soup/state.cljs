(ns dfornika.lisp-soup.state
  "The page's state. The world itself sits in a plain atom, because it
  changes every frame and nothing should re-render that often; the panel
  reads snapshots that are refreshed a few times a second."
  (:require [reagent.core :as r]
            [dfornika.lisp-soup.rules :as rules]
            [dfornika.lisp-soup.world :as world]))

;; the soup
(defonce !world (atom nil))

;; what the controls set
(defonce app (r/atom {:running? true
                      :speed    1
                      :panel?   false
                      :selected nil
                      ;; the view keeps the selected creature centred
                      :follow?  false
                      :seed     nil}))

;; refreshed a few times a second for the panel
(defonce stats (r/atom nil))

;; the selected creature as last seen, kept after it dies
(defonce inspected (r/atom nil))

(defn- url-seed []
  (let [s (.get (js/URLSearchParams. (.-search js/location)) "seed")
        n (when s (js/parseInt s 10))]
    (when (and n (not (js/isNaN n))) n)))

(defn- set-url-seed! [seed]
  (let [url (js/URL. (.-href js/location))]
    (.set (.-searchParams url) "seed" (str seed))
    (.replaceState js/history nil "" (.toString url))))

(defn- size-rules
  "A soup sized for a canvas `w` by `h` pixels: a small screen gets a
  smaller world with fewer creatures (half the full size at least), so
  they aren't drawn too tiny and a phone keeps up."
  [w h]
  (let [{:keys [area max-pop population]} (:world rules/default-rules)
        k (max 0.5 (min 1.0 (/ (* 3 w h) area)))]
    {:world {:area       (* k area)
             :max-pop    (js/Math.round (* k max-pop))
             :population (js/Math.round (* k population))}}))

(defn new-soup!
  "Start a soup from `seed` (or a fresh random one) shaped like a canvas
  `w` by `h` pixels."
  ([w h] (new-soup! (js/Math.floor (* (js/Math.random) 1e9)) w h))
  ([seed w h]
   (reset! !world (world/create seed (/ w h) (size-rules w h)))
   (reset! inspected nil)
   (swap! app assoc :seed seed :selected nil :follow? false)
   (set-url-seed! seed)))

(defn init!
  "Pick the seed; the soup itself starts once the canvas has a size."
  []
  (when-not (:seed @app)
    (swap! app assoc
           :panel? (> (.-innerWidth js/window) 900)
           :seed (or (url-seed) (js/Math.floor (* (js/Math.random) 1e9))))))

(defn select!
  "Select creature `id` (nil to clear) and follow it with the view."
  [id]
  (swap! app assoc :selected id :follow? (some? id))
  (if-let [c (and id (world/creature @!world id))]
    (do (reset! inspected {:creature c :alive? true})
        (swap! app assoc :panel? true))
    (reset! inspected nil)))

(defn refresh!
  "Update the panel's snapshots from the world."
  []
  (when-let [w @!world]
    (reset! stats (world/stats w))
    (when-let [id (:selected @app)]
      (if-let [c (world/creature w id)]
        (reset! inspected {:creature c :alive? true})
        (swap! inspected assoc :alive? false)))))
