(ns dfornika.lisp-soup.sound
  "A soft crackle for the reactions, made with Web Audio: each reaction
  is a tiny burst of filtered noise, louder and lower for a bigger burst.
  Off until someone turns it on (browsers only allow sound after a tap
  anyway), and rate-limited so a cascade crackles rather than roars.")

(defonce !audio (atom nil)) ; {:ctx :out :noise}

;; how many pops a second at most, and how many are saved up
(def ^:private max-rate 30)
(def ^:private max-saved 8)
(defonce !bucket (atom {:tokens max-saved :at 0}))

(defn- noise-buffer [^js ctx]
  (let [n   (js/Math.floor (* 0.5 (.-sampleRate ctx)))
        buf (.createBuffer ctx 1 n (.-sampleRate ctx))
        ^js data (.getChannelData buf 0)]
    (dotimes [i n] (aset data i (- (* 2 (js/Math.random)) 1)))
    buf))

(defn- ensure! []
  (or @!audio
      (when-let [Ctx (or (.-AudioContext js/window) (.-webkitAudioContext js/window))]
        (let [^js ctx (Ctx.)
              out  (.createGain ctx)
              comp (.createDynamicsCompressor ctx)]
          (.connect out comp)
          (.connect comp (.-destination ctx))
          (reset! !audio {:ctx ctx :out out :noise (noise-buffer ctx)})))))

(defn set-volume!
  "Set the loudness, 0 to 1."
  [v]
  (when-let [{:keys [^js ctx ^js out]} @!audio]
    (.setTargetAtTime (.-gain out) (* v v) (.-currentTime ctx) 0.05)))

(defn enable!
  "Turn the sound on at volume `v`. Call from a tap or click, so the
  browser allows it."
  [v]
  (when-let [{:keys [^js ctx]} (ensure!)]
    (when (= "suspended" (.-state ctx)) (.resume ctx))
    (set-volume! v)))

(defn disable! []
  (when-let [{:keys [^js ctx]} @!audio]
    (.suspend ctx)))

(defn- take-token! [now]
  (let [{:keys [tokens at]} @!bucket
        tokens (min max-saved (+ tokens (* max-rate (- now at))))]
    (if (>= tokens 1)
      (do (reset! !bucket {:tokens (dec tokens) :at now}) true)
      (do (reset! !bucket {:tokens tokens :at now}) false))))

(defn- click! [^js ctx out noise at burst]
  (let [b    (max 0.2 (min 3.0 burst))
        src  (.createBufferSource ctx)
        filt (.createBiquadFilter ctx)
        env  (.createGain ctx)
        len  (+ 0.004 (* 0.012 (js/Math.random)) (* 0.006 b))
        peak (* 0.35 (min 1.0 (/ (+ 0.4 b) 2.0)))]
    (set! (.-buffer src) noise)
    (set! (.-type filt) "bandpass")
    ;; bigger bursts pop lower
    (set! (.. filt -frequency -value) (/ (+ 1800 (* 4500 (js/Math.random))) (+ 0.7 (* 0.3 b))))
    (set! (.. filt -Q -value) (+ 0.8 (js/Math.random)))
    (.setValueAtTime (.-gain env) 0 at)
    (.linearRampToValueAtTime (.-gain env) peak (+ at 0.001))
    (.exponentialRampToValueAtTime (.-gain env) 0.0001 (+ at len))
    (.connect src filt)
    (.connect filt env)
    (.connect env out)
    (.start src at (* (js/Math.random) 0.45) (+ len 0.01))))

(defn crackle!
  "A pop for each reaction in `events` ([tick x y burst]), spread over
  the next few hundredths of a second, as many as the rate allows."
  [events]
  (when-let [{:keys [^js ctx out noise]} @!audio]
    (when (and (seq events) (= "running" (.-state ctx)))
      (let [now (.-currentTime ctx)]
        (doseq [[_ _ _ b] (take-last 12 events)]
          (when (take-token! now)
            (click! ctx out noise (+ now 0.01 (* 0.05 (js/Math.random))) b)))))))
