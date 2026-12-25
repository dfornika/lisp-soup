(ns dfornika.lisp-soup.palette
  "Colours as 0xRRGGBB integers, for PixiJS and CSS alike.")

(defn hsl->rgb
  "Hue, saturation and lightness, each 0-1, as an 0xRRGGBB integer."
  [h s l]
  (let [h (mod (double h) 1.0)
        q (if (< l 0.5) (* l (+ 1 s)) (- (+ l s) (* l s)))
        p (- (* 2 l) q)
        f (fn [t]
            (let [t (mod t 1.0)]
              (cond
                (< t (/ 1 6.0)) (+ p (* (- q p) 6 t))
                (< t 0.5)       q
                (< t (/ 2 3.0)) (+ p (* (- q p) (- (/ 2 3.0) t) 6))
                :else           p)))
        c (fn [x] (long (Math/round (* 255 (max 0.0 (min 1.0 x))))))]
    (+ (* 65536 (c (f (+ h (/ 1 3.0)))))
       (* 256 (c (f h)))
       (c (f (- h (/ 1 3.0)))))))

(defn css
  "An 0xRRGGBB integer as a CSS colour."
  [rgb]
  (let [hex (str "000000" #?(:clj (Long/toHexString rgb) :cljs (.toString rgb 16)))]
    (str "#" (subs hex (- (count hex) 6)))))
