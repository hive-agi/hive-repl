(ns hive-repl.trace.panel
  "Live trace panels in whatever vessels run. An eval only marks them as
   outdated; one thread paints, so a slow editor never slows an eval."
  (:require [hive-repl.feed :as feed]
            [hive-repl.supervisor :as supervisor]))

(def paint-ms "Shortest time between two paints." 300)

(defn panels
  "No panel open. DRAW answers the document of a trace query."
  [draw]
  {:draw draw :open (atom {}) :outdated? (atom false) :loop (atom nil)})

(defn touch! [{:keys [outdated?]}] (reset! outdated? true) nil)

(defn paint!
  "Show every open panel anew when something happened since the last paint."
  [{:keys [draw open outdated?]}]
  (locking open
    (when (and (seq @open) (compare-and-set! outdated? true false))
      (doseq [[id query] @open] (feed/show-panel! id (draw query))))))

(defn panel-id
  "One panel per QUERY; the one of everything is `repl-log`."
  [query]
  (apply str "repl-log" (for [[k v] (sort-by key (dissoc query :limit))] (str " " (name k) "=" v))))

(defn open!
  "Keep a panel of QUERY painted until it is closed. Answers its id."
  [{:keys [open loop] :as panels} query]
  (let [id (panel-id query)]
    (locking loop
      (swap! open assoc id query)
      (touch! panels)
      (when-not @loop
        (reset! loop (supervisor/every! "hive-repl-log-panel" paint-ms #(paint! panels)))))
    id))

(defn close!
  "Close the panel of QUERY, or every panel when it is nil. Answers their ids."
  [{:keys [open loop]} query]
  (locking loop
    (let [ids (if query (filterv @open [(panel-id query)]) (vec (keys @open)))]
      (locking open
        (swap! open #(apply dissoc % ids))
        (run! feed/close-panel! ids))
      (when (empty? @open)
        (supervisor/stop-loop! @loop)
        (reset! loop nil))
      ids)))
