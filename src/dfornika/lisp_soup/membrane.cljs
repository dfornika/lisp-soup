(ns dfornika.lisp-soup.membrane
  "Membranes: each cluster drawn as one soft, blobby cell with an
  opal-like rim.

  Every particle in a cluster of three or more is drawn as a big soft
  blob into a layer of its own, tinted by its cluster. A filter then
  reads that layer as a field: where the blobs add up past a threshold
  is inside a cell, and the band around the threshold is its rim. The
  rim's colour shifts with the way the edge faces and slowly with time,
  like a soap film or an opal, in 30 degree facets, with a few glints
  running along it. Reactions add a swelling blob of their own for a
  moment, so a membrane near one bulges and flares.

  It needs WebGL 2. Before using the filter we compile its shader once
  ourselves; if that fails, membranes stay off and `!status` says why.

  The rim is drawn a set number of texels thick, worked out from how far
  each texel is from the edge (the field over its slope), so it stays
  visible however far out the view is zoomed and on a small screen."
  (:require ["pixi.js" :as pixi]
            [reagent.core :as r]
            [dfornika.lisp-soup.chem :as chem]
            [dfornika.lisp-soup.palette :as palette]))

(def vertex
  "in vec2 aPosition;
out vec2 vTextureCoord;

uniform vec4 uInputSize;
uniform vec4 uOutputFrame;
uniform vec4 uOutputTexture;

vec4 filterVertexPosition( void )
{
    vec2 position = aPosition * uOutputFrame.zw + uOutputFrame.xy;
    position.x = position.x * (2.0 / uOutputTexture.x) - 1.0;
    position.y = position.y * (2.0*uOutputTexture.z / uOutputTexture.y) - uOutputTexture.z;
    return vec4(position, 0.0, 1.0);
}

vec2 filterTextureCoord( void )
{
    return aPosition * (uOutputFrame.zw * uInputSize.zw);
}

void main(void)
{
    gl_Position = filterVertexPosition();
    vTextureCoord = filterTextureCoord();
}
")

(def fragment
  "in vec2 vTextureCoord;
out vec4 finalColor;

uniform sampler2D uTexture;
uniform vec4 uInputSize;
uniform float uTime;
uniform float uRim;
// 1 when cells are coloured by what they are, not whose: the tint
// then fills the cell and colours its rim, and a shell is pale blue
uniform float uSolid;

float fieldAt(vec2 uv)
{
    return texture(uTexture, uv).a;
}

void main(void)
{
    vec4 c = texture(uTexture, vTextureCoord);
    float f = c.a;
    if (f < 0.04) {
        finalColor = vec4(0.0);
        return;
    }
    vec2 px = uInputSize.zw * 2.0;
    // the field's slope, per texel
    float gx = (fieldAt(vTextureCoord + vec2(px.x, 0.0)) - fieldAt(vTextureCoord - vec2(px.x, 0.0))) * 0.25;
    float gy = (fieldAt(vTextureCoord + vec2(0.0, px.y)) - fieldAt(vTextureCoord - vec2(0.0, px.y))) * 0.25;
    float t = 0.5;
    // how far this texel is from the edge, in texels (inside is positive),
    // so the rim is as thick as uRim whatever the zoom or screen
    float d = (f - t) / max(length(vec2(gx, gy)), 0.0005);
    // a shelled cell's tint is paler (see draw!): its rim is drawn
    // thicker and brighter, like armour
    vec3 tintc = c.rgb / max(f, 0.0001);
    float shell = mix(clamp((min(tintc.r, min(tintc.g, tintc.b)) - 0.4) / 0.5, 0.0, 1.0),
                      clamp((tintc.b - tintc.r) * 2.5, 0.0, 1.0), uSolid);
    float rim = 1.0 - smoothstep(0.0, uRim * (1.0 + 1.1 * shell), abs(d));
    float inside = smoothstep(0.0, 1.0, d);
    // which way the edge faces, snapped part way to 30 degree facets
    float ang = atan(gy, gx + 0.00001);
    float facet = floor(ang / 0.5236 + 0.5) * 0.5236;
    float a = mix(ang, facet, 0.6);
    // a thin film: the hue turns with the facing, the depth and time
    float film = a * 0.159 + uTime * 0.04 + f * 1.2;
    vec3 opal = 0.6 + 0.4 * cos(6.2832 * (film + vec3(0.0, 0.33, 0.67)));
    vec3 base = c.rgb / max(f, 0.0001);
    vec3 col = mix(opal, base, mix(0.3, 0.85, uSolid));
    float fill = mix(0.07, 0.24, uSolid);
    // a few glints running along the rim
    vec2 cell = floor(gl_FragCoord.xy / 5.0);
    float h = fract(sin(dot(cell, vec2(12.9898, 78.233))) * 43758.5453);
    float glint = step(0.992, fract(h + uTime * 0.05)) * rim;
    float alpha = clamp(rim * 0.7 + inside * fill + glint * 0.8, 0.0, 1.0);
    vec3 light = col * (rim * 0.75 * (1.0 + 0.5 * shell) + inside * fill) + vec3(glint * 0.8);
    finalColor = vec4(light, alpha);
}
")

(defn- problem
  "Why the membrane filter can't run on this renderer, or nil if it can:
  it needs WebGL 2 and its shader has to compile there."
  [^js renderer]
  (try
    (let [^js gl (.-gl renderer)]
      (cond
        (nil? gl) "this browser isn't drawing with WebGL"
        (not (and (exists? js/WebGL2RenderingContext) (instance? js/WebGL2RenderingContext gl)))
        "it needs WebGL 2"
        :else
        (let [sh (.createShader gl (.-FRAGMENT_SHADER gl))]
          (.shaderSource gl sh (str "#version 300 es\nprecision highp float;\n" fragment))
          (.compileShader gl sh)
          (let [ok (.getShaderParameter gl sh (.-COMPILE_STATUS gl))
                log (.getShaderInfoLog gl sh)]
            (.deleteShader gl sh)
            (when-not ok
              (js/console.warn "lisp-soup: the membrane shader didn't compile:" log)
              (str "its shader didn't compile (" log ")"))))))
    (catch :default e
      (js/console.warn "lisp-soup: membranes are off:" e)
      (str "setting it up failed (" (.-message e) ")"))))

;; nil until Pixi starts; then {:ok? true} or {:ok? false :reason "..."}
(defonce !status (r/atom nil))

(defonce !m (r/atom nil))

(defn setup!
  "Make the membrane layer and its filter, if this device can run it.
  Returns the layer (to add under the particles), or nil."
  [^js app texture]
  (if-let [why (problem (.-renderer app))]
    (do (reset! !status {:ok? false :reason why})
        nil)
    (let [layer    (pixi/Container.)
          uniforms (pixi/UniformGroup. #js {:uTime #js {:value 0 :type "f32"}
                                            :uRim #js {:value 3 :type "f32"}
                                            :uSolid #js {:value 0 :type "f32"}})
          filt     (pixi/Filter. #js {:glProgram (.from pixi/GlProgram #js {:vertex vertex
                                                                             :fragment fragment
                                                                             :name "lisp-soup-membrane"
                                                                             :preferredFragmentPrecision "highp"})
                                      :resources #js {:membraneUniforms uniforms}})]
      ;; one texel per screen pixel (not per device pixel), which a phone
      ;; manages and is plenty for a soft outline
      (set! (.-resolution filt) 1)
      (set! (.-filters layer) #js [filt])
      (reset! !m {:layer layer :filter filt :uniforms uniforms :texture texture})
      (reset! !status {:ok? true})
      layer)))

(def ^:private flare-life 40)

(defn ready?
  "Whether membranes can be drawn here."
  []
  (some? @!m))

(defn- neck
  "Blobs along the line from a dividing cell's middle `p` to its copy's
  `q`, so the two read as one cell with a waist: [[x y scale alpha] ...].
  The waist narrows as the copy grows (`k` 0-1), and when the copy is
  done (`pinch` 0-1) it fades shut from the middle out. (Fading, not
  shrinking: shrunk blobs would each still make a tiny cell, a string
  of beads.)"
  [[px py] [qx qy] k pinch]
  (let [d (js/Math.hypot (- qx px) (- qy py))
        m (max 2 (js/Math.ceil (/ d 6)))
        waist (* 0.62 (- 0.6 (* 0.2 k)))]
    (for [j (range 1 m)
          :let [t (/ j m)
                ;; 0 at the middle, 1 at the ends
                e (js/Math.abs (- (* 2 t) 1))
                sc (* waist (+ 0.75 (* 0.25 e)))
                ;; while pinching, the middle goes first
                a (* 0.55 (max 0 (- 1 (* pinch (+ 1.6 (* -1.2 e))))))]
          :when (> a 0.03)]
      [(+ px (* t (- qx px))) (+ py (* t (- qy py))) sc a])))

(defn draw!
  "Draw the membranes for soup `cw` around view centre (cx, cy), or hide
  them when `on?` is false. `near` maps a world coordinate to its copy
  nearest the view. `roots` gives each particle's cluster root, and
  `divs` the cells dividing now (see render's `dividing`): each pair is
  drawn joined by a narrowing waist. `phenotype`, if given, is a tint
  for each particle's cell, in place of its lineage's colour."
  [cw {:keys [cx cy scale]} on? near roots divs phenotype]
  (when-let [{:keys [^js layer ^js uniforms ^js filter texture]} @!m]
    (set! (.-visible layer) (boolean on?))
    (when on?
      (set! (.. uniforms -uniforms -uTime) (mod (/ (js/performance.now) 1000) 1000))
      ;; the rim about 4 world units thick, but never thinner than a
      ;; pixel and a half, or a zoomed-out phone loses it
      (set! (.. uniforms -uniforms -uRim) (max 1.5 (* 4 scale (.-resolution filter))))
      (set! (.. uniforms -uniforms -uSolid) (if phenotype 1 0))
      (let [{:keys [n w h ^ints parent ^ints lin tick]} cw
            ^doubles xs (:x cw) ^doubles ys (:y cw)
            ^ints roots roots
            sizes (js/Int32Array. n)
            _ (dotimes [i n] (aset sizes (aget roots i) (inc (aget sizes (aget roots i)))))
            ;; a dividing cell and its copy show however small they are
            _ (doseq [{[a b] :roots} divs] (aset sizes a (max 3 (aget sizes a))) (aset sizes b (max 3 (aget sizes b))))
            flares (filterv (fn [[t]] (< (- tick t) flare-life)) (:events cw))
            necks (into [] (mapcat (fn [{:keys [p q k pinch lin]}]
                                     (map #(conj % lin) (neck p q k pinch))))
                        divs)
            need (+ n (count flares) (count necks))
            kids (.-children layer)]
        (while (< (.-length kids) need)
          (let [^js s (pixi/Sprite. texture)]
            (.set (.-anchor s) 0.5)
            (set! (.-blendMode s) "add")
            (.addChild layer s)))
        (dotimes [i n]
          (let [^js s (aget kids i)
                r (aget roots i)]
            (if (< (aget sizes r) 3)
              (set! (.-visible s) false)
              (let [l (if lin (aget lin r) 0)
                    hue (mod (* 0.618034 (if (pos? l) l (+ 1000 r))) 1.0)
                    ;; a shell pales the tint toward silver
                    sh (if-let [^doubles a (:shell cw)] (aget a i) 0)]
                (set! (.-visible s) true)
                (.set (.-position s) (near cx (aget xs i) w) (near cy (aget ys i) h))
                (.set (.-scale s) 0.62 0.62)
                (set! (.-alpha s) 0.55)
                (set! (.-tint s) (if phenotype
                                   (aget ^js phenotype i)
                                   (palette/hsl->rgb hue (* 0.5 (- 1 (* 0.8 sh))) (+ 0.6 (* 0.35 sh)))))))))
        ;; reactions swell the membranes near them for a moment
        (doseq [[k [t x y b]] (map-indexed vector flares)]
          (let [^js s (aget kids (+ n k))
                age (/ (- tick t) flare-life)
                sc (* (+ 0.4 (* 0.35 (js/Math.sqrt (min b 16)))) (+ 0.5 age))]
            (set! (.-visible s) true)
            (.set (.-position s) (near cx x w) (near cy y h))
            (.set (.-scale s) sc sc)
            (set! (.-alpha s) (* 0.6 (- 1 age)))
            (set! (.-tint s) 0xffffff)))
        ;; the waists of dividing cells
        (let [base (+ n (count flares))]
          (doseq [[k [x y sc a l]] (map-indexed vector necks)]
            (let [^js s (aget kids (+ base k))]
              (set! (.-visible s) true)
              (.set (.-position s) x y)
              (.set (.-scale s) sc sc)
              (set! (.-alpha s) a)
              (set! (.-tint s) (palette/hsl->rgb (mod (* 0.618034 l) 1.0) 0.5 0.6)))))
        (loop [k need]
          (when (< k (.-length kids))
            (set! (.-visible ^js (aget kids k)) false)
            (recur (inc k))))))))

(defn show-raw!
  "For checking a device: show the soft blobs the cells are made from
  as they are, without the filter that turns them into outlines."
  [raw?]
  (when-let [{:keys [^js layer ^js filter]} @!m]
    (set! (.-filters layer) (if raw? #js [] #js [filter]))))

(defn forget! []
  (when-let [{:keys [^js layer]} @!m]
    (.removeChildren layer)))
