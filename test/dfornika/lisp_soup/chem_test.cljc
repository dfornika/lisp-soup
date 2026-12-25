(ns dfornika.lisp-soup.chem-test
  (:require [clojure.test :refer [deftest is testing]]
            [dfornika.lisp-soup.chem :as chem]
            [dfornika.lisp-soup.seeds :as seeds]))

(deftest programs-round-trip
  (testing "a seed program broken into particles reads back the same"
    (doseq [{:keys [program]} seeds/seeds]
      (let [parts (chem/decompose program)
            children (reduce (fn [ch [i [_ p]]] (if p (update ch p conj i) ch))
                             (vec (repeat (count parts) []))
                             (map-indexed vector parts))
            w {:forms (mapv first parts) :children children}]
        (is (= program (chem/program w 0)))
        (is (= (meta program) (meta (chem/program w 0))))))))

(defn- consistent? [{:keys [n parent children kind]}]
  (and (every? (fn [i] (every? #(= i (aget parent %)) (nth children i))) (range n))
       (every? (fn [j] (let [p (aget parent j)]
                         (or (neg? p) (some #{j} (nth children p)))))
               (range n))
       (every? (fn [i] (<= (count (nth children i)) (chem/valence (aget kind i)))) (range n))))

(deftest a-soup-of-particles
  (let [w0 (chem/create 3 1.5 {:world {:particles 300 :area 250000}})
        w  (chem/run w0 600)
        s  (chem/stats w)]
    (is (= 300 (:n w) (:particles s)))
    (is (= 600 (:tick w)))
    (is (pos? (:formed s)) "bonds form")
    (is (pos? (:broken s)) "and break")
    (is (true? (boolean (consistent? w0))))
    (is (true? (boolean (consistent? w))))
    (testing "no loops: every particle reaches a root"
      (is (every? #(neg? (aget (:parent w) (chem/root-of w %))) (range (:n w)))))
    (testing "everything stays in the world"
      (is (every? #(< -1e-9 (aget (:x w) %) (:w w)) (range (:n w))))
      (is (every? #(< -1e-9 (aget (:y w) %) (:h w)) (range (:n w)))))
    (testing "the same seed gives the same soup"
      (let [w2 (chem/run (chem/create 3 1.5 {:world {:particles 300 :area 250000}}) 600)]
        (is (= (vec (:x w)) (vec (:x w2))))
        (is (= (vec (:parent w)) (vec (:parent w2))))))
    (testing "every cluster reads as a program"
      (let [i (first (filter #(seq (nth (:children w) %)) (range (:n w))))
            root (chem/root-of w i)]
        (is (seq? (chem/program w root)))
        (is (= (count (chem/cluster w root))
               (count (filter seq? (tree-seq seq? seq (chem/program w root))))))))))

(deftest changing-rules-live
  (let [w (chem/create 1 1.0 {:world {:particles 50 :area 60000}})
        w (chem/step w)]
    (is (= 2.0 (get-in (chem/set-rule w [:forces :strength] 2.0) [:rules :forces :strength])))
    (let [w2 (chem/set-rule w [:water :current] 0.0)]
      (is (every? zero? (map :amp (get-in w2 [:fluid :modes])))))
    (let [t (chem/random-table (constantly 0.75))
          w3 (chem/set-rule w [:table] t)]
      (is (nil? (:matrix w3)))
      (is (= t (get-in w3 [:rules :table]))))))

(defn- lone
  "A soup of a few particles with these forms, bonded parent-first as
  given ([form parent-index]), placed in a row, with no water, no pull
  and no jostling, so only the code moves them."
  [parts]
  (let [n (count parts)
        w (chem/create 1 1.0 {:world {:particles n :area 400000 :clustered 0.0}
                              :forces {:strength 0.0 :heat 0.0}
                              :bonds {:decay 0.0 :fuse 9.0}
                              :water {:current 0.0}})
        parent (int-array (map #(or (second %) -1) parts))]
    (assoc w
           :forms (mapv first parts)
           :kind (int-array (map #(chem/kind-of (first %)) parts))
           :parent parent
           :children (reduce (fn [ch [i [_ p]]] (if p (update ch p conj i) ch))
                             (vec (repeat n [])) (map-indexed vector parts))
           :x (double-array (map #(+ 300.0 (* 11 %)) (range n)))
           :y (double-array n 300.0))))

(deftest code-runs
  (testing "a swimming chain moves toward its head"
    (let [w  (lone [['(do) nil] ['(swim 9) 0] ['(swim 9) 1]])
          w2 (chem/run w 60)
          cx (fn [w] (/ (reduce + (:x w)) 3))]
      ;; the head (particle 0) is at the small-x end of the row
      (is (< (cx w2) (- (cx w) 5)))
      (is (< (aget (:energy w2) 1) 3.0) "swimming costs energy")
      (is (pos? (get-in w2 [:acts "swim"])))))
  (testing "eating in the light gains energy"
    (let [w  (lone [['(eat) nil]])
          w2 (chem/run w 100)]
      (is (> (aget (:energy w2) 0) 3.0))))
  (testing "glow shines"
    (let [w2 (chem/step (lone [['(glow 9) nil]]))]
      (is (> (aget (:glow w2) 0) 0.5)))))

(deftest reactions
  (testing "two touching particles react by the table: they change kind,
            their forms change with them, and the burst heats and shoves"
    (let [w (-> (lone [['(eat) nil] ['(swim 1) nil]])
                (assoc-in [:rules :reactions] [{:when '[eat swim] :near nil
                                                :makes '[glow do] :burst 2.0 :snap true}])
                (assoc-in [:rules :react :rate] 1000.0))
          ;; the pair are 11 apart; touching is under 10, so move them closer
          w (assoc w :x (double-array [300.0 306.0]))
          w1 (chem/step w)]
      (is (= 1 (:reacted w1)))
      (is (= '[glow do] (mapv #(nth chem/kinds (aget (:kind w1) %)) [0 1])))
      (is (= '[glow do] (mapv first (:forms w1))))
      (is (every? pos? (seq (:heat w1))))
      (is (= 1 (count (:events w1))))
      (is (true? (boolean (consistent? w1))))))
  (testing "a reaction that needs a third kind nearby waits for it"
    (let [w (-> (lone [['(eat) nil] ['(swim 1) nil]])
                (assoc-in [:rules :reactions] [{:when '[eat swim] :near 'copy
                                                :makes '[eat swim] :burst 1.0}])
                (assoc-in [:rules :react :rate] 1000.0))
          w (assoc w :x (double-array [300.0 306.0]))]
      (is (zero? (:reacted (chem/run w 5))))))
  (testing "a long run with reactions keeps the soup consistent"
    (let [w (chem/run (chem/create 3 1.5 {:world {:particles 300 :area 200000}
                                          :react {:rate 3.0}}) 300)]
      (is (pos? (:reacted w)))
      (is (true? (boolean (consistent? w))))
      (is (= (seq (:kind w)) (map chem/kind-of (:forms w)))))))

(deftest springy-bonds
  (testing "every particle carries a :stiff, and the soup keeps it as an array"
    (let [w (chem/create 4 1.5 {:world {:particles 200 :area 150000}})]
      (is (every? #(number? (:stiff (meta %))) (:forms w)))
      (is (= (map #(chem/stiffness %) (:forms w)) (seq (:stiff w))))))
  (testing "a stiff bond pulls back harder than a floppy one, and the
            springiness slider softens both"
    (let [pull (fn [st give]
                 (let [w (-> (lone [['(do) nil] ['(eat) 0]])
                             (assoc :stiff (double-array [0.5 st]))
                             (assoc :x (double-array [300.0 320.0]))
                             (assoc-in [:rules :bonds :give] give)
                             (assoc-in [:rules :react :rate] 0.0))
                       w1 (chem/step w)]
                   ;; how fast the stretched child heads back toward its parent
                   (- (aget (:vx w1) 1))))]
      (is (> (pull 1.0 0.0) (pull 0.1 0.0) 0.0))
      (is (> (pull 1.0 0.0) (pull 1.0 1.0) 0.0)))))

(deftest copying
  (let [base (-> (lone [['(do) nil] ['(copy) 0] ['^{:stiff 0.9} (eat) 0]
                        ['(do) nil] ['(copy) nil] ['(eat) nil] ['(swim 1) nil]])
                 (assoc-in [:rules :reactions] [])
                 (update-in [:rules :code] merge {:slip 0.0 :drop 0.0 :extra 0.0 :drift 0.0})
                 (assoc :energy (double-array 7 8.0))
                 (assoc :lin (int-array [5 5 5 0 0 0 0])))]
    (testing "a cluster that runs copy builds a copy of itself from loose parts"
      (let [w (chem/run base 400)
            roots (filter #(neg? (aget (:parent w) %)) (range (:n w)))
            copy-root (first (filter #(and (not= 0 %) (= 3 (count (chem/cluster w %)))) roots))]
        (is (= 1 (:copies w)))
        (is (some? copy-root))
        (is (= (chem/program w 0) (chem/program w copy-root)))
        (is (= {:lineage 5 :generation 1 :parent (chem/program base 0)}
               (dissoc (chem/lineage w copy-root) :birth)))
        (testing "and the copy carries the template's metadata"
          (is (= 0.9 (:stiff (meta (nth (:forms w) (first (filter #(= 'eat (first (nth (:forms w) %)))
                                                                    (chem/cluster w copy-root)))))))))
        (is (true? (boolean (consistent? w))))
        (testing "the swim particle it didn't need is still loose"
          (is (neg? (aget (:parent w) 6))))
        (testing "the copy is born under its parent in the family tree, and the two part"
          (let [b (:birth (chem/lineage w copy-root))
                pb (:birth (chem/lineage w 0))]
            (is (some? b))
            (is (some? pb))
            (is (= pb (:parent (get (:births w) b))))
            (is (nil? (:parent (get (:births w) pb))))
            (is (= (chem/program w copy-root) (:self (get (:births w) b))))
            (is (= 1 (count (:divisions w))))))))
    (testing "copying costs energy"
      (let [w (chem/run (assoc-in base [:rules :code :copy-cost] 50.0) 400)]
        (is (zero? (:copies w)))))))

(deftest stirring
  (testing "a drag pushes the water, and a tap's ring pushes particles away"
    (let [w (-> (lone [['(eat) nil] ['(eat) nil]])
                (assoc :x (double-array [300.0 330.0]) :y (double-array [300.0 300.0])))
          dragged (chem/run (chem/stir w 330 300 2.0 0.0) 2)
          poked (chem/run (chem/poke w 300 300 1.0) 20)]
      (is (> (aget (:x dragged) 1) (+ 330.0 0.5)))
      (is (empty? (:inputs dragged)))
      (is (> (aget (:x poked) 1) 331.0))
      (is (= 1 (count (:waves poked)))))))

(deftest angles
  (testing "a bond turns toward the angle in its particle's :angle"
    (doseq [want [90 120 180 -90]]
      (let [forms ['(when) '(do) (with-meta '(eat) {:angle want})]
            w (-> (lone [[(forms 0) nil] [(forms 1) 0] [(forms 2) 1]])
                  (assoc :bend (double-array (map chem/bend forms)))
                  (assoc-in [:rules :reactions] [])
                  ;; start them bent the wrong way, a little
                  (assoc :x (double-array [300.0 311.0 316.0]) :y (double-array [300.0 300.0 309.0])))
            w (chem/run w 400)
            ang (fn [i] (Math/atan2 (- (aget (:y w) i) (aget (:y w) 1)) (- (aget (:x w) i) (aget (:x w) 1))))
            d (* (/ 180.0 Math/PI) (- (ang 2) (ang 0)))
            d (- d (* 360 (Math/floor (/ (+ d 180) 360))))]
        (is (< (Math/abs (- (if (and (= want 180) (neg? d)) (+ d 360) d) want)) 20)
            (str "wanted " want ", got " d))))))

(deftest family-tree
  (testing "every seed cluster starts as a founder"
    (let [w (chem/create 3 1.5 {:world {:particles 300 :area 200000}})
          roots (filter #(and (neg? (aget (:parent w) %)) (pos? (aget (:lin w) %))) (range (:n w)))]
      (is (seq roots))
      (is (every? #(nil? (:parent (get (:births w) (aget (:born w) %)))) roots))
      (is (= (count roots) (count (:births w))))))
  (testing "the tree forgets extinct branches after a while, but keeps the
            ancestors of the living, folding away the long-dead ones with
            a single line below them"
    (let [prune #'chem/prune-births
          C {:fade 100 :tree-max 1000}
          b0 {0 {:parent nil} 1 {:parent 0} 2 {:parent 1} 3 {:parent 1} 4 {:parent 3}
              5 {:parent 2}}
          b1 (prune b0 #{2 4} 10000 C)
          b2 (prune b1 #{2 4} 20000 C)]
      (is (= #{0 1 2 3 4 5} (set (keys b1))))
      (is (= 10000 (:died (get b1 5))))
      (is (nil? (:died (get b1 2))))
      (is (= #{0 1 2 4} (set (keys b2))))
      (is (= 1 (:parent (get b2 4))))
      (testing "and past its size limit, the longest-dead leaves go first"
        (let [b (into {0 {:parent nil}} (for [i (range 1 11)] [i {:parent 0 :died (* 10 i)}]))
              out (prune b #{0} 50 {:fade 1000 :tree-max 6})]
          (is (= #{0 6 7 8 9 10} (set (keys out)))))))))

(deftest biting
  (let [base (-> (lone [['(do) nil] ['(bite) 0] ['(eat) nil] ['(eat) 2]])
                 (assoc-in [:rules :reactions] [])
                 (update-in [:rules :code] merge {:bite-rate 1.0 :graft 0.0})
                 (assoc :energy (double-array 4 2.0))
                 (assoc :lin (int-array [1 1 2 2])))]
    (testing "a biter takes a small cluster of another lineage whole and digests it"
      (let [w (chem/run base 8)]
        (is (pos? (:bitten w)))
        (is (every? #(neg? (aget (:parent w) %)) [2 3]))
        (is (empty? (nth (:children w) 2)))
        (is (> (aget (:energy w) 1) 2.0))))
    (testing "but leaves its own lineage alone"
      (let [w (chem/run (assoc base :lin (int-array [1 1 1 1])) 3)]
        (is (zero? (:bitten w)))
        (is (= 2 (aget (:parent w) 3)))))
    (testing "and now and then grafts an intact branch on whole"
      (let [w (chem/run (assoc-in base [:rules :code :graft] 1.0) 8)]
        (is (pos? (:grafted w)))
        (is (= 1 (aget (:lin w) 2)))
        (is (= 0 (chem/root-of w 2)))))))

(deftest links
  (let [base (-> (lone [['(link) nil] ['(do) 0] ['(eat) 1] ['(eat) 1] ['(do) 0] ['(eat) 4] ['(eat) 4]])
                 (assoc-in [:rules :reactions] []))]
    (testing "a link's cells are cells of their own"
      (let [cells (chem/cell-roots (:n base) (:parent base) (:kind base))]
        (is (= [0 1 1 1 4 4 4] (vec cells)))))
    (testing "and its tethers are long ropes: they pull far cells in to about
              their length, but don't push near ones away"
      (let [d (fn [w i j] (Math/hypot (- (aget (:x w) i) (aget (:x w) j)) (- (aget (:y w) i) (aget (:y w) j))))
            far (chem/run (assoc base :x (double-array [300 400 411 422 200 189 178])) 400)
            near (chem/run (assoc base :x (double-array [300 320 331 342 280 269 258])) 400)]
        (is (< 40 (d far 0 1) 70))
        (is (< 40 (d far 0 4) 70))
        (is (< (d near 0 1) 40))
        (is (< (d near 0 4) 40))
        (is (< (d far 1 2) 16))))))

(deftest arms-race
  (let [tr (fn [m] (map #(double (get m % 0.0)) chem/trait-keys))
        base (fn [biter prey]
               (-> (lone [['(do) nil] ['(bite) 0] ['(eat) nil] ['(eat) 2]])
                   (assoc-in [:rules :reactions] [])
                   (update-in [:rules :code] merge {:bite-rate 1.0 :graft 0.0 :upkeep 0.0})
                   (assoc :energy (double-array 4 2.0))
                   (assoc :lin (int-array [1 1 2 2]))
                   ;; each particle carries its cell's traits
                   (assoc :traits (double-array (concat (tr biter) (tr biter) (tr prey) (tr prey))))))]
    (testing "a shell turns bites from a hunter with no fang"
      (let [w (chem/run (base {} {:shell 1.0}) 8)]
        (is (pos? (:blocked w)))
        (is (zero? (:bitten w)))))
    (testing "a sharp fang gets through it"
      (let [w (chem/run (base {:fang 1.0} {:shell 0.5}) 8)]
        (is (pos? (:bitten w)))))
    (testing "venom stings whoever eats it, unless it's tough"
      (let [stung (chem/run (base {:fang 1.0} {:venom 1.0}) 8)
            tough (chem/run (base {:fang 1.0 :tough 1.0} {:venom 1.0}) 8)]
        (is (pos? (:stung stung)))
        (is (zero? (:stung tough)))))
    (testing "a cell's traits are the average of what its particles carry"
      (let [w (chem/run (-> (base {:fang 0.7} {:shell 0.4})
                            (assoc-in [:rules :code :bite-rate] 0.0)
                            (update :traits (fn [a] (doto (aclone a) (aset 13 0.0)))))
                        1)]
        (is (= 0.7 (aget (:fang w) 1)))
        (is (< 0.19 (aget (:shell w) 3) 0.21))))
    (testing "and a copy carries its parent's, give or take"
      (let [w (-> (lone [['(do) nil] ['(copy) 0] ['(eat) 0] ['(do) nil] ['(copy) nil] ['(eat) nil]])
                  (assoc-in [:rules :reactions] [])
                  (update-in [:rules :code] merge {:slip 0.0 :drop 0.0 :extra 0.0 :upkeep 0.0})
                  (assoc :energy (double-array 6 8.0))
                  (assoc :lin (int-array [5 5 5 0 0 0]))
                  (assoc :traits (double-array (concat (tr {:shell 0.5}) (tr {:shell 0.5}) (tr {:shell 0.5})
                                                       (repeat 12 0.0))))
                  (chem/run 400))]
        (is (= 1 (:copies w)))
        (is (< 0.43 (aget (:shell w) 3) 0.57))))))
