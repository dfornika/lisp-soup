(ns dfornika.lisp-soup.seeds
  "The hand-written creatures a soup starts from, as EDN. Metadata on a
  list sets its segment's look; plain lists get a look from their code."
  (:require #?(:clj [clojure.edn :as edn] :cljs [cljs.reader :as edn])
            [dfornika.lisp-soup.lang :as lang]))

(def seeds-edn
  "[{:name \"drifter\" :hue 0.33
     :about \"A plant: soaks up light, copies itself when it's full.\"
     :program
     ^{:len 26 :width 9 :stiff 0.7}
     (do ^{:curve 0.6 :len 18} (eat)
         ^{:curve -0.6 :len 18} (eat)
         ^{:len 14 :stiff 0.2} (when (> energy 6) (copy))
         (glow light))}

    {:name \"swimmer\" :hue 0.55
     :about \"Swims and wanders, grazing as it goes.\"
     :program
     ^{:len 18 :width 7}
     (do (swim 3)
         (turn (- rnd 4))
         ^{:len 32 :stiff 0.1 :curve 0.3} (eat)
         (when (> energy 7) ^{:hue 0.95 :width 5} (copy)))}

    {:name \"seeker\" :hue 0.12
     :about \"Swims while it's dark, stops to feed where it's bright.\"
     :program
     (do (if (< light 4) (swim 4) (eat))
         (eat)
         (turn 1)
         (when (> energy 5) (copy) (copy)))}

    {:name \"whirl\" :hue 0.68
     :about \"Spins the water around itself.\"
     :program
     ^{:width 10}
     (do (stir 3)
         (eat)
         (eat)
         ^{:curve 1.0 :stiff 0.05 :len 40} (when (> energy 6) (rep 2 (copy))))}

    {:name \"sharer\" :hue 0.9
     :about \"Passes its plasmids to whoever comes close.\"
     :program
     ^{:len 22}
     (do (eat)
         (when (> near 1) ^{:hue 0.5 :width 12 :curve -0.8} (share))
         (swim 1)
         (when (> energy 6) (copy)))}

    {:name \"biter\" :hue 0.02
     :about \"A hunter: bites whoever comes close, grazes when no one does.\"
     :program
     ^{:len 20 :width 8 :stiff 0.6}
     (do (swim 3)
         (when (> near 0) ^{:len 16 :curve 0.5 :width 9} (bite))
         (eat)
         (turn (- rnd 4))
         (when (> energy 7) (copy)))}

    {:name \"budder\" :hue 0.42
     :about \"Grows from cuttings: the limb holding its bud pinches off as a new creature.\"
     :program
     ^{:len 16 :width 8}
     (do (glow 2)
         ^{:len 22 :curve -0.4} (do (eat) (eat) (when (> energy 6) (bud))))}

    {:name \"twins\" :hue 0.75
     :about \"A colony of two cells on a tether: one feeds, one swims, and energy flows between them. Its daughters often stay tethered.\"
     :program
     ^{:stay 0.5}
     (link (do (eat) (eat) (glow light))
           (do (swim 3) (turn (- rnd 4)) (when (> energy 6) (copy))))}]")

(defn- clean
  "Keep only the metadata that means something to the body."
  [form]
  (if (lang/form? form)
    (lang/make-list (map clean form) (lang/clean-meta (meta form)))
    form))

(def seeds
  (mapv #(update % :program clean) (edn/read-string seeds-edn)))
