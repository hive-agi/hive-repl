(ns hive-repl.feed
  "The pool as neutral hive-vessel documents: text for a verb, a live panel in
   whatever vessel runs, and a lens on one agent."
  (:require [clojure.string :as str]
            [hive-spi.vessel :as vessel]
            [hive-vessel.doc :as d]
            [hive-vessel.renderer :as renderer]
            [taoensso.timbre :as log]))

(def panel-id "repl")

(defn- ago [ms]
  (let [s (quot (max 0 ms) 1000)]
    (cond (< s 60) (str s "s") (< s 3600) (str (quot s 60) "m") :else (str (quot s 3600) "h"))))

(defn- pct [n of] (when (and n of (pos? of)) (quot (* 100 n) of)))

(defn- load-line [{:keys [running queued lease]}]
  (str (if (seq running)
         (str (count running) " eval(s): " (str/join ", " (distinct (map :agent running))))
         "free")
       (when (pos? (or queued 0)) (str ", " queued " waiting"))
       (when lease (str ", leased to " (:owner lease)))))

(defn- vitals-line [{:keys [heap-used-mb heap-max-mb rss-mb cpu-pct threads gc-count gc-ms]}]
  (str "heap " heap-used-mb "/" heap-max-mb " MB (" (pct heap-used-mb heap-max-mb) "%)"
       (when rss-mb (str ", rss " rss-mb " MB"))
       (when cpu-pct (str ", cpu " cpu-pct "%"))
       ", " threads " threads, gc " gc-count "x " gc-ms " ms"))

(defn- jvm-blocks [{:keys [id dir port pid status owned? aliases heap sessions idle-ms stale-deps?
                           vitals history stats] :as j}]
  (let [{:keys [evals failed p50-ms max-ms]} stats]
    (remove nil?
            [(d/heading (str id " (" (name status) ")") 2)
             (d/fields
              (cond-> [["dir" (str dir)]
                       ["process" (str "port " (or port "-") ", pid " (or pid "-")
                                       (if owned? (str ", heap cap " heap) ", attached, not ours"))]
                       ["load" (str (load-line j) ", last used " (ago idle-ms) " ago")]]
                (seq aliases)          (conj ["aliases" (str/join " " aliases)])
                vitals                 (conj ["vitals" (vitals-line vitals)])
                (pos? (or evals 0))    (conj ["evals" (str evals ", " failed " failed, p50 " p50-ms
                                                           " ms, max " max-ms " ms")])))
             (when stale-deps?
               (d/para "deps files changed since this JVM started; a new spawn gets a fresh one" :warn))
             (when (< 1 (count history))
               (d/sparkline (mapv :heap-used-mb history)))
             (when (seq sessions)
               (d/table ["session" "agent" "evals"]
                        (mapv (fn [s] [(:name s) (:agent s) (str (:evals s))]) sessions)))])))

(defn- event-line [now {:keys [type at agent jvm session ms outcome reason code]}]
  (str (ago (- now at)) " ago  " (name type)
       (when agent (str "  " agent))
       (when-let [where (or session jvm)] (str "  " where))
       (when ms (str "  " ms " ms"))
       (when (and outcome (not= :ok outcome)) (str "  " (name outcome)))
       (when reason (str "  " reason))
       (when code (str "  " (first (str/split-lines code))))))

(defn- events-blocks [now events]
  (when (seq events)
    [(d/heading "recent" 2)
     (d/items (mapv #(event-line now %) (reverse events)))]))

(defn pool-doc
  "Doc of SNAPSHOT and EVENTS (oldest first)."
  [{:keys [at jvms]} events]
  (apply d/doc (str "repl: " (count jvms) " JVM(s), " (count (mapcat :sessions jvms)) " session(s)")
         (concat (if (seq jvms)
                   (mapcat jvm-blocks jvms)
                   [(d/para "no REPL runs; `code repl spawn` starts one" :muted)])
                 (events-blocks at events))))

(defn agent-doc
  "Doc of AGENT's sessions and evals, or nil when it has none."
  [{:keys [at jvms]} events agent]
  (let [mine   (filter (fn [j] (some #(= agent (:agent %)) (:sessions j))) jvms)
        events (filter #(= agent (:agent %)) events)]
    (when (or (seq mine) (seq events))
      (apply d/doc (str "repl: " agent)
             (concat (when (seq mine)
                       [(d/fields (mapv (fn [j] [(:id j) (str (load-line j)
                                                              (when-let [v (:vitals j)]
                                                                (str ", heap " (:heap-used-mb v) "/"
                                                                     (:heap-max-mb v) " MB")))])
                                        mine))])
                     (events-blocks at events))))))

(defn text [doc] (d/plain-text doc))

(defn agent-lens
  "Olympus lens: the focused agent's evals, from hive.repl's hooks. Nil when it
   has none."
  [hooks agent]
  (when-let [view (:repl/agent-doc hooks)]
    (view (:agent/id agent))))

;; -----------------------------------------------------------------------------
;; Live panel
;; -----------------------------------------------------------------------------

(defn- render-all! [op]
  (doseq [[id r] @renderer/renderers]
    (try (vessel/render! r [op])
         (catch Exception e
           (log/debug "repl panel not rendered in" id (ex-message e))))))

(defn show-panel! [id doc] (render-all! {:op :ui/show-panel :panel/id id :doc doc}))

(defn close-panel! [id] (render-all! {:op :ui/close-panel :panel/id id}))

(defn vessels
  "Names of the vessels that registered a renderer. Whether an editor runs
   behind one is not known here."
  []
  (mapv #(if (keyword? %) (subs (str %) 1) (str %)) (sort-by str (keys @renderer/renderers))))

(defn show! [doc] (show-panel! panel-id doc))
(defn close! [] (close-panel! panel-id))
