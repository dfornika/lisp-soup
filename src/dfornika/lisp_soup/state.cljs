(ns dfornika.lisp-soup.state
  "The page's state. The soup itself sits in a plain atom, because it
  changes every frame and nothing should re-render that often; the panel
  reads snapshots that are refreshed a few times a second."
  (:require [reagent.core :as r]
            [dfornika.lisp-soup.chem :as chem]
            [dfornika.lisp-soup.rng :as rng]))

;; the soup
(defonce !chem (atom nil))

;; what the controls set
(defonce app (r/atom {:running? true
                      :speed    1
                      :panel?   false
                      ;; the particle whose cluster is picked
                      :picked   nil
                      ;; the view keeps the picked cluster centred
                      :follow?  false
                      ;; the crackle of reactions, off until asked for
                      ;; what a touch does: :select (tap picks, drag pans)
                      ;; or :stir (drag pushes the water, tap sends a ring)
                      :mode     :select
                      ;; how hard a drag pushes the water and a tap's ring shoves
                      :stir-strength 2.5
                      ;; how bonds are drawn: :lines, :faint or :hidden
                      :bonds    :hidden
                      ;; a soft halo round every particle
                      :glow?    true
                      ;; each cluster drawn as a cell with an opal rim
                      :membranes? true
                      :sound?   false
                      :volume   0.5
                      :seed     nil}))

;; for the panel: counts, the rules as they stand, and the picked cluster
(defonce chem-stats (r/atom nil))
(defonce chem-rules (r/atom nil))
(defonce chem-picked (r/atom nil))

(defn soup [] @!chem)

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
  smaller soup with fewer particles (half at least), so they aren't drawn
  too tiny and a phone keeps up."
  [w h]
  (let [{:keys [area particles]} (:world chem/default-rules)
        k (max 0.5 (min 1.0 (/ (* 3 w h) area)))]
    {:world {:area      (* k area)
             :particles (js/Math.round (* k particles))}}))

(defn new-soup!
  "Start a soup from `seed` (or a fresh random one) shaped like a canvas
  `w` by `h` pixels."
  ([w h] (new-soup! (js/Math.floor (* (js/Math.random) 1e9)) w h))
  ([seed w h]
   (reset! !chem (chem/create seed (/ w h) (size-rules w h)))
   (reset! chem-rules (:rules @!chem))
   (reset! chem-picked nil)
   (swap! app assoc :seed seed :picked nil :follow? false)
   (set-url-seed! seed)))

(defn set-chem-rule!
  "Change a rule while it runs (see `chem/set-rule`)."
  [path v]
  (swap! !chem chem/set-rule path v)
  (reset! chem-rules (:rules @!chem)))

(defn new-table!
  "A fresh random attraction table."
  []
  (set-chem-rule! [:table] (chem/random-table (rng/stream (js/Math.floor (* (js/Math.random) 1e9))))))

(defn new-reactions!
  "A fresh random reaction table."
  []
  (set-chem-rule! [:reactions] (chem/random-reactions (rng/stream (js/Math.floor (* (js/Math.random) 1e9))))))

(defn stir!
  "Push the water at world (x, y) by (fx, fy)."
  [x y fx fy]
  (swap! !chem chem/stir x y fx fy))

(defn poke!
  "Send a ring out from world (x, y)."
  [x y]
  (swap! !chem chem/poke x y (* 0.9 (:stir-strength @app 1.0))))

(defn pick-particle!
  "Pick the cluster of particle `i` (nil to clear), and follow it."
  [i]
  (swap! app assoc :picked i :follow? (some? i))
  (when i (swap! app assoc :panel? true))
  (reset! chem-picked nil))

(defn init!
  "Pick the seed; the soup itself starts once the canvas has a size."
  []
  (when-not (:seed @app)
    (swap! app assoc
           :panel? (> (.-innerWidth js/window) 900)
           :seed (or (url-seed) (js/Math.floor (* (js/Math.random) 1e9))))))

(defn refresh!
  "Update the panel's snapshots from the soup."
  []
  (when-let [cw @!chem]
    (reset! chem-stats (chem/stats cw))
    (if-let [i (:picked @app)]
      (let [root (chem/root-of cw i)]
        (reset! chem-picked (merge {:size (count (chem/cluster cw root))
                                    :program (chem/program cw root)}
                                   (chem/lineage cw root))))
      (reset! chem-picked nil))))
