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

  It needs WebGL. Before using the filter we compile its shader once
  ourselves; if that fails, membranes stay off."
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

float fieldAt(vec2 uv)
{
    return texture(uTexture, uv).a;
}

void main(void)
{
    vec4 c = texture(uTexture, vTextureCoord);
    float f = c.a;
    vec2 px = uInputSize.zw * 2.0;
    float gx = fieldAt(vTextureCoord + vec2(px.x, 0.0)) - fieldAt(vTextureCoord - vec2(px.x, 0.0));
    float gy = fieldAt(vTextureCoord + vec2(0.0, px.y)) - fieldAt(vTextureCoord - vec2(0.0, px.y));
    float t = 0.5;
    float rim = smoothstep(t - 0.12, t, f) * (1.0 - smoothstep(t, t + 0.25, f));
    float inside = smoothstep(t, t + 0.15, f);
    if (rim + inside < 0.002) {
        finalColor = vec4(0.0);
        return;
    }
    // which way the edge faces, snapped part way to 30 degree facets
    float ang = atan(gy, gx + 0.00001);
    float facet = floor(ang / 0.5236 + 0.5) * 0.5236;
    float a = mix(ang, facet, 0.6);
    // a thin film: the hue turns with the facing, the depth and time
    float film = a * 0.159 + uTime * 0.04 + f * 1.2;
    vec3 opal = 0.6 + 0.4 * cos(6.2832 * (film + vec3(0.0, 0.33, 0.67)));
    vec3 base = c.rgb / max(f, 0.0001);
    vec3 col = mix(opal, base, 0.3);
    // a few glints running along the rim
    vec2 cell = floor(gl_FragCoord.xy / 5.0);
    float h = fract(sin(dot(cell, vec2(12.9898, 78.233))) * 43758.5453);
    float glint = step(0.992, fract(h + uTime * 0.05)) * rim;
    float alpha = clamp(rim * 0.7 + inside * 0.07 + glint * 0.8, 0.0, 1.0);
    vec3 light = col * (rim * 0.75 + inside * 0.07) + vec3(glint * 0.8);
    finalColor = vec4(light, alpha);
}
")

(defn- compiles?
  "Whether the fragment shader compiles on this renderer's WebGL."
  [^js renderer]
  (try
    (let [^js gl (.-gl renderer)]
      (when (and gl (exists? js/WebGL2RenderingContext) (instance? js/WebGL2RenderingContext gl))
        (let [sh (.createShader gl (.-FRAGMENT_SHADER gl))]
          (.shaderSource gl sh (str "#version 300 es\nprecision highp float;\n" fragment))
          (.compileShader gl sh)
          (let [ok (.getShaderParameter gl sh (.-COMPILE_STATUS gl))]
            (when-not ok
              (js/console.warn "lisp-soup: membranes are off, the shader didn't compile:"
                               (.getShaderInfoLog gl sh)))
            (.deleteShader gl sh)
            (boolean ok)))))
    (catch :default e
      (js/console.warn "lisp-soup: membranes are off:" e)
      false)))

;; {:layer :filter :uniforms :texture}, once set up; a reagent atom so
;; the toolbar shows the Cells button once it's known to work
(defonce !m (r/atom nil))

(defn setup!
  "Make the membrane layer and its filter, if this device can run it.
  Returns the layer (to add under the particles), or nil."
  [^js app texture]
  (when (compiles? (.-renderer app))
    (let [layer    (pixi/Container.)
          uniforms (pixi/UniformGroup. #js {:uTime #js {:value 0 :type "f32"}})
          filt     (pixi/Filter. #js {:glProgram (.from pixi/GlProgram #js {:vertex vertex
                                                                             :fragment fragment
                                                                             :name "lisp-soup-membrane"})
                                      :resources #js {:membraneUniforms uniforms}})]
      ;; on a small screen, work at half resolution
      (set! (.-resolution filt) (if (< (.-innerWidth js/window) 760) 0.5 1))
      (set! (.-filters layer) #js [filt])
      (reset! !m {:layer layer :filter filt :uniforms uniforms :texture texture})
      layer)))

(def ^:private flare-life 40)

(defn draw!
  "Draw the membranes for soup `cw` around view centre (cx, cy), or hide
  them when `on?` is false. `near` maps a world coordinate to its copy
  nearest the view."
  [cw {:keys [cx cy]} on? near]
  (when-let [{:keys [^js layer ^js uniforms texture]} @!m]
    (set! (.-visible layer) (boolean on?))
    (when on?
      (set! (.. uniforms -uniforms -uTime) (/ (js/performance.now) 1000))
      (let [{:keys [n w h ^ints parent ^ints lin tick]} cw
            ^doubles xs (:x cw) ^doubles ys (:y cw)
            roots (chem/cluster-roots n parent)
            sizes (js/Int32Array. n)
            _ (dotimes [i n] (aset sizes (aget roots i) (inc (aget sizes (aget roots i)))))
            flares (filterv (fn [[t]] (< (- tick t) flare-life)) (:events cw))
            need (+ n (count flares))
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
                    hue (mod (* 0.618034 (if (pos? l) l (+ 1000 r))) 1.0)]
                (set! (.-visible s) true)
                (.set (.-position s) (near cx (aget xs i) w) (near cy (aget ys i) h))
                (.set (.-scale s) 0.62 0.62)
                (set! (.-alpha s) 0.55)
                (set! (.-tint s) (palette/hsl->rgb hue 0.5 0.6))))))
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
        (loop [k need]
          (when (< k (.-length kids))
            (set! (.-visible ^js (aget kids k)) false)
            (recur (inc k))))))))

(defn forget! []
  (when-let [{:keys [^js layer]} @!m]
    (.removeChildren layer)))
