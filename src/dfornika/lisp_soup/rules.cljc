(ns dfornika.lisp-soup.rules
  "The soup's rules, as one EDN map. Every number that tunes the
  simulation lives here, so it can be read, saved and changed as data."
  (:require [dfornika.lisp-soup.mutate :as mutate]))

(def default-rules
  {:world    {:area        1300000  ; world units², shaped to the screen
              :cell        40       ; water grid cell size
              :population  28       ; creatures at the start
              :max-pop     110      ; the reaper keeps the soup this size
              :min-pop     6}       ; below this, a seed creature drifts in
   :run      {:budget      24}      ; steps per creature per tick
   :energy   {:start       12.0
              :cap         40.0
              :base        0.002    ; lost per tick just living
              :per-node    0.0003   ; lost per tick per program node
              :eat         0.03     ; gained per eat per tick in full light
              :eat-cap     3        ; eats per tick that count
              :swim        0.0015   ; per unit of swimming
              :stir        0.001    ; per unit of stirring
              :glow        0.0004   ; per unit of glow
              :share       0.6}     ; per plasmid passed on
   :copy     {:speed       0.02     ; nodes copied per copy per tick
              :per-node    0.35     ; energy per node copied
              :min-energy  4.0      ; copying stalls below this
              :max-per-tick 3}
   :life     {:max-age     5400     ; ticks (about 90 s at normal speed)
              :age-jitter  0.4}
   :motion   {:swim        0.05     ; push per unit of swimming
              :turn        0.004    ; turn per unit of turning
              :drag        0.94     ; velocity kept per tick
              :spin-drag   0.85
              :max-speed   4.0
              :push-back   0.25     ; how much of a stroke shoves the water
              :stir        0.02}    ; how hard stir swirls the water
   :share    {:range       80
              :cooldown    240}     ; ticks between plasmid passes
   :bite     {:range       70       ; how close the nearest creature must be
              :cooldown    20       ; ticks between bites
              :cost        0.1      ; energy per bite tried
              :amount      6.0      ; energy a bite takes from the bitten
              :gain        0.9      ; share of that the biter keeps
              :limb        0.35     ; chance a bite tears off a limb
              :per-node    0.25}    ; energy per node of a limb eaten
   :bud      {:cooldown    1200     ; ticks between buds
              :min-energy  14.0     ; budding stalls below this
              :per-node    0.6      ; energy to grow each node of the bud
              :give        0.35}    ; share of the parent's energy the bud takes
   :sense    {:near        70}
   :light    {:patches     4
              :base        0.08}
   :fluid    {:current     0.45     ; background current strength
              :modes       3
              :pull        0.01
              :viscosity   0.15
              :damping     0.995
              :iterations  10}
   :mutation mutate/default-rates})

(defn merge-rules
  "`default-rules` with `overrides` merged in, one level deep."
  [overrides]
  (merge-with (fn [a b] (if (and (map? a) (map? b)) (merge a b) b))
              default-rules overrides))
