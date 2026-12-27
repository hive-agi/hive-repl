#!/usr/bin/env bb
;; Draws the hive-repl splash in VectorCraft, headless.
;;
;;   bb dev/art/splash.clj <vectorcraft-cli> <out-dir> [composition] [scale]
;;
;; Computes the geometry, sends it as drawing commands to
;; `vectorcraft-cli mcp --headless`, and saves <composition>.vectorcraft and
;; <composition>.png in <out-dir>. Compositions: lattice, combs, chain, and mark
;; (no text, transparent). finish_gimp.py then does the raster finish.
(ns splash
  (:require [babashka.process :as p]
            [cheshire.core :as json]
            [clojure.java.io :as io]
            [clojure.string :as str]))

(def W 1600)
(def H 840)
(def pi Math/PI)

;; ---------------------------------------------------------------- colour

(defn hex->rgb [s] (mapv #(Integer/parseInt (subs s % (+ 2 %)) 16) [1 3 5]))
(defn rgb->hex [c] (apply format "#%02x%02x%02x"
                          (map #(int (Math/round (double (max 0 (min 255 %))))) c)))
(defn clamp [lo hi x] (max lo (min hi x)))
(defn mix [a b t]
  (rgb->hex (map #(+ %1 (* (clamp 0 1 t) (- %2 %1))) (hex->rgb a) (hex->rgb b))))
(defn ramp [stops t]
  (let [n (dec (count stops)) x (* (clamp 0 1 t) n) i (min (dec n) (int x))]
    (mix (nth stops i) (nth stops (inc i)) (- x i))))
(defn smooth [a b x] (let [t (clamp 0 1 (/ (- x a) (double (- b a))))] (* t t (- 3 (* 2 t)))))

(def ground "#120c05")
(def comb-line "#2b1c0b")
(def cream "#ffe9bd")
(def agents-ramp ["#5a370a" "#a85f10" "#dd8420" "#f2a03a"])  ; left comb
(def jvm-ramp    ["#84480c" "#dc8a1e" "#ffc056" "#ffe0a0"])  ; right comb

;; -------------------------------------------------------------- geometry

(defn lemniscate
  "Point at t on a Bernoulli lemniscate: half width a, stretched ky in y.
  It crosses itself at t = pi/2 and t = 3pi/2."
  [{:keys [cx cy a ky]} t]
  (let [s (Math/sin t) c (Math/cos t) d (inc (* s s))]
    [(+ cx (/ (* a c) d)) (+ cy (/ (* a ky s c) d))]))

(defn samples [curve t0 t1 n]
  (mapv #(lemniscate curve (+ t0 (* (- t1 t0) (/ % (double n))))) (range (inc n))))

(defn dist [[x y] [u v]] (Math/hypot (- x u) (- y v)))
(defn nearest [pts q] (reduce #(min %1 (dist %2 q)) 1e9 pts))

(defn hexagon
  "SVG path of a hexagon; rot 0 has a corner straight up."
  ([c r] (hexagon c r 0))
  ([[x y] r rot]
   (str "M" (str/join "L" (for [k (range 6) :let [a (+ rot (* k (/ pi 3)) (- (/ pi 2)))]]
                            (format "%.2f %.2f" (+ x (* r (Math/cos a))) (+ y (* r (Math/sin a))))))
        "Z")))

(defn grid
  "Centres of a pointy-top comb of radius r that covers the canvas and has a
  cell centred on [ox oy]."
  [r [ox oy]]
  (let [dx (* r (Math/sqrt 3)) dy (* 1.5 r)
        rows (inc (int (/ H dy))) cols (inc (int (/ W dx)))]
    (for [j (range (- rows) (inc rows)) i (range (- cols) (inc cols))
          :let [x (+ ox (* dx (+ i (if (odd? j) 0.5 0)))) y (+ oy (* dy j))]
          :when (and (< (- r) x (+ W r)) (< (- r) y (+ H r)))]
      [x y])))

(defn curve-path [curve t0 t1 closed?]
  (str "M" (str/join "L" (map (fn [[x y]] (format "%.2f %.2f" x y)) (samples curve t0 t1 240)))
       (when closed? "Z")))

;; ------------------------------------------------------------- operations

(defn path [d & {:as o}] {:id "draw_path" :params (merge {:d d :fill "none" :stroke "none"} o)})
(defn cell [c r fill & [rot]] (path (hexagon c r (or rot 0)) :fill fill))
(defn text [s x y size color & {:as o}]
  {:tool "add_text" :args (merge {:text s :x x :y y :size size :color color
                                  :font "Source Sans 3" :justify "center"} o)})

(defn backdrop [r centre]
  [(path (format "M0 0H%dV%dH0Z" W H) :fill ground :name "ground")
   (path (apply str (map #(hexagon % (* r 0.93)) (grid r centre)))
         :stroke comb-line :strokeWidth 1.2 :name "dim comb")])

(defn glow [curve width blur opacity color]
  (path (curve-path curve 0 (* 2 pi) true) :stroke color :strokeWidth width :opacity opacity
        :name "glow" :effects [{:effect "blur.gaussian" :params {:radius blur}}]))

(defn title [y]
  [(text "hive-repl" (/ W 2) y 92 cream :name "title")
   (text "warm REPLs for agents" (/ W 2) (+ y 63) 37 "#f0c47a" :name "line")])

(defn bee
  "A bee at [x y], scaled by k, flying right, tilted by deg."
  [[x y] k deg]
  (let [a (Math/toRadians deg)
        at (fn [[u v]]
             (format "%.2f %.2f"
                     (+ x (* k (- (* u (Math/cos a)) (* v (Math/sin a)))))
                     (+ y (* k (+ (* u (Math/sin a)) (* v (Math/cos a)))))))
        line (fn [& uv] (str "M" (str/join "L" (map at uv))))
        blob (fn [u v ru rv rot]
               (str (apply line
                           (for [i (range 40)
                                 :let [t (* i (/ pi 20))
                                       p (* ru (Math/cos t)) q (* rv (Math/sin t))]]
                             [(+ u (- (* p (Math/cos rot)) (* q (Math/sin rot))))
                              (+ v (+ (* p (Math/sin rot)) (* q (Math/cos rot))))]))
                    "Z"))
        ;; the abdomen narrows to a point at the back
        half (fn [u] (* 13 (Math/sqrt (max 0 (- 1 (Math/pow (/ (- u 2) 16) 2))))
                        (if (neg? u) (- 1 (* 0.012 u u 0.12)) 1)))
        side (fn [s u0 u1] (for [i (range 13) :let [u (+ u0 (* (- u1 u0) (/ i 12.0)))
                                                    h (if (< u -2) (* 13 (/ (+ u 27) 25.0) (- 2 (/ (+ u 27) 25.0))) (half u))]]
                             [u (* s h)]))
        body (fn [u0 u1] (str (apply line (concat (side -1 u0 u1) (reverse (side 1 u0 u1)))) "Z"))
        feeler (fn [& uv] (path (apply line uv) :stroke "#e0a850" :strokeWidth (* k 1.5)
                                :cap "round" :join "round" :name "antenna"))]
    [(path (blob -9 -20 8 18 -0.62) :fill "#c9a468" :opacity 80 :name "far wing")
     (path (blob 4 -22 8.5 20 0.12) :fill cream :opacity 92 :name "near wing")
     (path (body -27 18) :fill "#f7ad3e" :name "body")
     (path (body -27 -21) :fill "#a85f10" :name "sting")
     (path (body -16 -10.5) :fill "#2a1807" :name "stripe")
     (path (body -4.5 1.5) :fill "#2a1807" :name "stripe")
     (path (blob 20 0 8.5 8.5 0) :fill "#ffc45c" :name "head")
     (path (blob 23 -1.5 2.6 3.2 0) :fill "#2a1807" :name "eye")
     (feeler [22 -7.5] [25 -14] [30 -17.5])
     (feeler [18 -8] [19.5 -15] [23.5 -19.5])]))

;; ----------------------------------------------------------- compositions

(defn strands
  "The lit cells of a comb of radius r within w of the lemniscate. At the
  crossing the lower strand loses only the cells that touch the upper one, so
  the dark gap is one cell wide on each side."
  [{:keys [cx cy a] :as curve} r w]
  (let [over (samples curve 0 pi 260) under (samples curve pi (* 2 pi) 260)
        off (fn [[x _]] (/ (Math/abs (- x (double cx))) a))
        cells (for [c (grid r [cx cy])
                    :let [da (nearest over c) db (nearest under c)
                          mid? (< (off c) 0.36)
                          top? (and mid? (< da (* 0.86 w)))]]
                {:c c :mid? mid? :top? top? :d (if top? da (if mid? db (min da db)))})
        upper (map :c (filter :top? cells))
        touches? (fn [c] (some #(< (dist c %) (* 1.9 r)) upper))]
    (for [{:keys [c mid? top? d]} cells
          :let [k (- 1 (/ d w))]
          :when (and (< (if (< (off c) 0.26) 0.14 0) k)
                     (or top? (not mid?) (not (touches? c))))
          ;; full cells along the gap, so both edges of it are crisp
          :let [edge (if (< (off c) 0.2) 0.3 0)
                tone (+ 0.08 (Math/pow (max edge k) 0.8))
                x (/ (- (first c) cx) (double a))]]
      (cell c (* r (+ 0.62 (* 0.31 (smooth 0 0.4 (max edge k)))))
            (mix (ramp agents-ramp tone) (ramp jvm-ramp tone) (smooth -0.125 0.125 x))))))

(def MID "Height of the crossing in every composition." 342)

(defn prompt
  "user=> centred on [x y]. Two pieces, so the font does not join = and >
  into an arrow."
  [[x y] em color]
  (let [adv (* 0.6 em)
        piece (fn [s i] (text s (+ (- x (* 3 adv)) (* i adv)) (+ y (* 0.33 em)) em color
                              :font "JetBrains Mono" :justify "left" :name "prompt"))]
    [(piece "user=" 0) (piece ">" 5)]))

(defn lattice
  "One comb over the whole picture. The cells near the lemniscate light up; they
  are largest on its spine. The upper strand passes over the lower one."
  []
  (let [a 540
        curve {:cx 800 :cy MID :a a :ky 1.13}
        lobe (fn [t0]
               (path (curve-path curve (+ t0 0.42) (- (+ t0 pi) 0.42) false)
                     :stroke "#c46a10" :strokeWidth 80 :opacity 42 :name "glow"
                     :effects [{:effect "blur.gaussian" :params {:radius 34}}]))
        left (- 800 (* 0.597 a)) right (+ 800 (* 0.597 a))
        seat (fn [x color]
               (path (hexagon [x MID] 108) :fill "#1d1206" :stroke color :strokeWidth 5))]
    (concat (backdrop 15.5 [800 MID])
            [(lobe (- (/ pi 2))) (lobe (/ pi 2))]
            (strands curve 15.5 57)
            [(seat left "#e8902c")
             (text "( )" left (+ MID 23) 68 "#f2a03a" :font "JetBrains Mono" :name "agents")
             (seat right "#ffc45c")]
            (prompt [right MID] 41 "#ffe0a0")
            (bee [794 (- MID 190)] 1.75 -10)
            (title 724))))

(defn mark
  "The symbol alone on a transparent ground, with fewer and larger cells, for
  small sizes. The golds are deep enough for a white page."
  []
  (with-redefs [jvm-ramp ["#b8690f" "#dd8a1c" "#f0a42c" "#f7b53c"]
                agents-ramp ["#7a430c" "#a85f10" "#c8700f" "#de8318"]]
    (doall (strands {:cx 600 :cy 300 :a 500 :ky 1.12} 27 62))))

(defn arm
  "Cells threaded on the curve from t0 to t1, as [centre radius angle]. They
  stand edge to edge, the first on t0 and the last on t1."
  [curve size t0 t1]
  (let [n 3000 pts (samples curve t0 t1 n)
        us (vec (reductions + 0 (map (fn [p q] (/ (dist p q) (size p))) pts (rest pts))))
        total (peek us) k (Math/round (/ total 1.80))]
    (for [j (range (inc k))
          :let [u (* total (/ j (double k)))
                i (min (dec n) (count (take-while #(< % (- u 1e-9)) us)))
                [x0 y0] (pts (max 0 (dec i))) [x1 y1] (pts (inc i))]]
      [(pts i) (size (pts i)) (Math/atan2 (- y1 y0) (- x1 x0))])))

(defn chain
  "Single cells threaded on the lemniscate, growing towards the outer ends. The
  upper strand runs through the crossing; the lower one stops a crisp gap short
  of it on each side and dims as it goes under."
  []
  (let [a 572
        curve {:cx 800 :cy MID :a a :ky 1.10}
        size (fn [[x _]] (+ 27 (* 21 (Math/pow (/ (Math/abs (- x 800.0)) a) 0.9))))
        q (/ pi 2)
        upper (concat (arm curve size q 0) (rest (arm curve size q pi)))
        clear 0.152 ; where the first whole cell of the lower strand fits
        lower (mapcat (fn [[t0 t1]] (butlast (arm curve size t0 t1)))
                      [[(- (* 3 q) clear) pi] [(+ (* 3 q) clear) (* 2 pi)]])
        link (fn [under? [[x _ :as c] s ang]]
               (let [side (smooth 560 1040 x)
                     tone (+ 0.42 (* 0.45 (/ (- s 27) 21.0)))
                     dim (if under? (* 0.38 (- 1 (smooth 45 130 (Math/abs (- x 800.0))))) 0)
                     fill (mix (mix (ramp agents-ramp tone) (ramp jvm-ramp tone) side) ground dim)]
                 [(cell c (* 0.96 s) fill ang)
                  (cell c (* 0.64 s) (mix fill "#b4600c" 0.42) ang)]))]
    (concat (backdrop 40 [800 MID])
            [(glow curve 60 34 42 "#c46a10")]
            (mapcat (partial link true) lower)
            (mapcat (partial link false) upper)
            [(text "(" 368 (+ MID 51) 150 "#dd8420" :font "JetBrains Mono" :name "open")
             (text ")" 1232 (+ MID 51) 150 "#ffc45c" :font "JetBrains Mono" :name "close")]
            (prompt [522 MID] 41 "#ffe0a0")
            [(path (format "M1061 %dH1095V%dH1061Z" (- MID 32) (+ MID 32)) :fill "#ffe0a0" :name "cursor")]
            (bee [794 (- MID 186)] 1.75 -10)
            (title 724))))

(defn combs
  "Each loop is filled with comb and rimmed with honey: two whole combs that
  touch where the rims cross."
  []
  (let [a 610 ky 1.20 r 21 rim-w 24
        curve {:cx 800 :cy MID :a a :ky ky}
        rim (samples curve 0 (* 2 pi) 600)
        left (- 800 (* 0.60 a)) right (+ 800 (* 0.60 a))
        inside? (fn [[x y]]
                  (let [u (/ (- x 800) (double a)) v (/ (- y MID) (* a ky)) q (+ (* u u) (* v v))]
                    (< (* q q) (- (* u u) (* v v)))))
        honey {:gradient {:kind "linear" :start [(- 800 a) MID] :end [(+ 800 a) MID]
                          :stops [{:offset 0 :color "#d9781a"} {:offset 0.42 :color "#f2a03a"}
                                  {:offset 0.62 :color "#ffc45c"} {:offset 1 :color "#ffe0a0"}]}}
        strand (fn [t0 t1] (path (curve-path curve t0 t1 false) :stroke honey :strokeWidth rim-w
                                 :cap "round" :join "round" :name "rim"))]
    (concat (backdrop r [800 MID])
            [(glow curve 60 34 42 "#c46a10")]
            (for [[x y :as c] (grid r [800 MID])
                  :let [d (nearest rim c)
                        room (- d (/ rim-w 2) 5)       ; no cell reaches the rim
                        seat (if (< x 800) left right)
                        ;; the middle of each comb is dark, for the lettering
                        light (smooth 98 215 (Math/hypot (- x seat) (* 1.45 (- y MID))))
                        size (min room (* r (+ 0.80 (* 0.12 light))))]
                  :when (and (inside? c) (> size (* 0.66 r)) (< 60 (Math/abs (- x 800.0))))
                  :let [tone (* 0.92 light)]]
              (cell c size (mix "#24160a" (ramp (if (< x 800) agents-ramp jvm-ramp) tone)
                                (smooth 0 0.35 light))))
            [(strand pi (* 2 pi))
             (path (curve-path curve (- (/ pi 2) 0.16) (+ (/ pi 2) 0.16) false)
                   :stroke "#0a0602" :strokeWidth 48 :opacity 90 :name "shadow"
                   :effects [{:effect "blur.gaussian" :params {:radius 8}}])
             (strand 0 pi)
             (text "( )" left (+ MID 29) 86 "#f7ad3e" :font "JetBrains Mono" :name "agents")]
            (prompt [right MID] 54 "#ffe9bd")
            (bee [794 (- MID 196)] 1.75 -10)
            (title 724))))

(def compositions {"lattice" lattice "chain" chain "combs" combs "mark" mark})

;; ------------------------------------------------------------ VectorCraft

(defn session [cli]
  (let [proc (p/process [cli "mcp" "--headless"] {:err (io/file "/dev/null")})
        out (io/writer (:in proc)) in (io/reader (:out proc)) n (atom 0)
        rpc (fn [method params]
              (let [id (swap! n inc)]
                (.write out (str (json/generate-string {:jsonrpc "2.0" :id id :method method :params params}) "\n"))
                (.flush out)
                (loop []
                  (let [line (or (.readLine in) (throw (ex-info "VectorCraft ended" {})))
                        m (json/parse-string line true)]
                    (cond (not= id (:id m)) (recur)
                          (or (:error m) (get-in m [:result :isError]))
                          (throw (ex-info (subs line 0 (min 900 (count line))) {}))
                          :else (:result m))))))]
    (rpc "initialize" {:protocolVersion "2025-06-18" :capabilities {}
                       :clientInfo {:name "hive-repl-splash" :version "1"}})
    {:call (fn [tool args] (rpc "tools/call" {:name tool :arguments args}))
     :close #(do (.close out) @proc)}))

(defn run-op [{:keys [call]} op]
  (if (vector? op)
    (call "command_batch" {:steps op})
    (let [{:keys [tool args]} op
          r (call tool (dissoc args :name))
          id (:id (json/parse-string (get-in r [:content 0 :text]) true))]
      (when-let [nm (:name args)]
        (call "run_command" {:command "object.setProps" :params {:ids [id] :name nm}})))))

(defn group-ops
  "Runs of draw_path steps travel as batches; order is kept."
  [ops]
  (->> (partition-by #(boolean (:tool %)) ops)
       (mapcat #(if (:tool (first %)) % (map vec (partition-all 200 %))))))

(defn -main [cli out-dir & [which scale]]
  (let [which (or which "lattice")
        ops ((compositions which))
        {:keys [call close] :as s} (session cli)
        file #(str (.getAbsolutePath (io/file out-dir (str which %))))]
    (call "run_command" {:command "file.new" :params (if (= which "mark") {:width 1200 :height 600} {:width W :height H})})
    (doseq [o (group-ops ops)] (run-op s o))
    (call "save_file" {:path (file ".vectorcraft")})
    (call "export" {:path (file ".png") :scale (if scale (parse-double scale) 1)})
    (close)
    (println which (count ops) "objects ->" (file ".png"))))

(when (= *file* (System/getProperty "babashka.file"))
  (apply -main *command-line-args*))
