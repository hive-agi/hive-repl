(ns hive-repl.addon
  "IAddon shell: builds the service, contributes the verbs, runs the supervisor
   and takes everything back on shutdown."
  (:require [clojure.java.io :as io]
            [hive-addon.protocol :as proto]
            [hive-addon.registry.commands :as commands]
            [hive-repl.cider :as cider]
            [hive-repl.config :as config]
            [hive-repl.feed :as feed]
            [hive-repl.host :as host]
            [hive-repl.jvms :as jvms]
            [hive-repl.process :as process]
            [hive-repl.runtime :as rt]
            [hive-repl.supervisor :as supervisor]
            [hive-repl.telemetry :as telemetry]
            [hive-repl.trace :as trace]
            [hive-repl.trace.export :as export]
            [hive-repl.trace.file :as file]
            [hive-repl.trace.panel :as panel]
            [hive-repl.trace.view :as view]
            [hive-repl.verbs :as verbs]
            [hive-repl.wire :as wire]
            [taoensso.timbre :as log]))

(def addon-id "hive.repl")
(def addon-key :hive-repl)
(def host-tool "code")

(defn- transcripts
  "Where transcripts go under DIR, or nil when they are off; then what a crash
   left there is deleted too."
  [{:repl/keys [trace? trace-files? trace-file-max]} dir]
  (let [files (file/files (io/file dir "trace") trace-file-max)]
    (if (and trace? trace-files?) files (file/retain! files (constantly nil)))))

(defn machine-parts
  "The service's ports over this machine."
  [config]
  (let [dir    (or (:repl/state-dir config) (host/default-state-dir))
        ledger (host/ledger dir)]
    {:config      config
     :launcher    (process/launcher config (str (io/file dir "logs")))
     :wire        (wire/wire)
     :host        (host/machine)
     :ledger      ledger
     :transcripts (transcripts config (:dir ledger))
     :exporter    (export/open config)
     :bus         (telemetry/bus (:repl/events-max config) telemetry/host-sinks)}))

(defn- pool-doc [svc]
  (feed/pool-doc (supervisor/snapshot svc) (telemetry/recent (:bus svc) 20)))

(def agent-evals "Traced evals the lens on one agent shows." 5)

(defn- agent-doc [svc agent]
  (let [entries (:entries (trace/select (:trace svc) {:agent agent :limit agent-evals}))]
    (some-> (feed/agent-doc (supervisor/snapshot svc)
                            (telemetry/recent (:bus svc) 20 #(= agent (:agent %))) agent)
            (update :doc/blocks #(into (vec %) (view/blocks entries))))))

(defn- trace-doc [svc query]
  (view/log-doc (panel/panel-id query) (:entries (trace/select (:trace svc) query))))

(defn- tidy!
  "Drop what the trace keeps for sessions that are gone."
  [{:keys [trace transcripts pool]}]
  (let [names #(keys (:sessions @pool))]
    (trace/retain-sessions! trace names)
    (file/retain! transcripts names)))

(defn- follow!
  "Keep transcripts, PANELS and exported spans in step with the evals and
   sessions of SVC."
  [{:keys [trace transcripts exporter bus config] :as svc} panels]
  (trace/subscribe! trace ::transcripts #(file/write! transcripts %))
  (trace/subscribe! trace ::panels (fn [_] (panel/touch! panels)))
  (when exporter
    (trace/subscribe! trace ::spans (export/follow exporter {:text? (:repl/export-code? config)})))
  (telemetry/subscribe! bus ::tidy
                        #(when (contains? #{:session-closed :jvm-stopped :jvm-died} (:type %)) (tidy! svc)))
  (tidy! svc))

(declare stop!)

(defn start!
  "A running system over PARTS: JVMs adopted, verbs contributed, supervisor on.
   A start that throws leaves nothing registered or running."
  [{:keys [config] :as parts}]
  (let [svc      (rt/service parts)
        panel?   (atom (:repl/panel? config))
        refresh! (fn [] (when @panel? (feed/show! (pool-doc svc))))
        panels   (panel/panels #(trace-doc svc %))
        system   {:svc svc :panel? panel? :refresh! refresh! :panels panels}
        seat     (cider/seat system (:repl/cider config) #(rt/now svc))
        system   (assoc system :seat seat)]
    (try
      (follow! svc panels)
      (let [adopted (jvms/adopt! svc)]
        (commands/contribute! host-tool addon-key (verbs/contribution system))
        (cider/take! seat)
        (assoc system
               :adopted adopted
               :loop (supervisor/start-loop! svc (fn [_] (cider/ensure! seat) (tidy! svc) (refresh!)))))
      (catch Exception e
        (stop! system)
        (throw e)))))

(defn stop! [{:keys [svc seat panel? panels] :as system}]
  (supervisor/stop-loop! (:loop system))
  (cider/leave! seat)
  (commands/retract! host-tool addon-key)
  (when @panel? (feed/close!))
  (panel/close! panels nil)
  (file/retain! (:transcripts svc) (constantly nil))
  (supervisor/shutdown! svc)
  (export/close! (:exporter svc))
  nil)

(defn- health-of [{:keys [svc]}]
  (let [{:keys [jvms]} (supervisor/snapshot svc)]
    {:status  :ok
     :details (let [export (export/status (:exporter svc))]
                (cond-> {:jvms     (mapv #(select-keys % [:id :dir :port :status :owned?]) jvms)
                         :sessions (count (mapcat :sessions jvms))}
                  export (assoc :export export)))}))

(defrecord ReplAddon [seed make-parts state]
  proto/IAddon
  (addon-id [_] addon-id)
  (addon-type [_] :native)
  (capabilities [_] #{:tools :schema :health-reporting :nrepl-pool})
  (initialize! [_ runtime-config]
    (locking state
      (if (:svc @state)
        {:success? true :already-initialized? true}
        (try
          (let [system (start! (make-parts (config/build seed runtime-config)))]
            (reset! state system)
            {:success? true :errors []
             :metadata {:subdomain (str host-tool " " verbs/subdomain)
                        :adopted   (:adopted system)}})
          (catch Exception e
            (log/error e "hive-repl did not start")
            {:success? false :errors [(str (ex-message e) (some->> (ex-data e) :problems (str " ")))]})))))
  (shutdown! [_]
    (locking state
      (when (:svc @state) (stop! @state))
      (reset! state {}))
    nil)
  ;; No standalone root: the surface is the `code repl ...` subdomain.
  (tools [_] [])
  (schema-extensions [_] {host-tool verbs/schema-ext})
  (health [_] (if (:svc @state) (health-of @state) {:status :down :details {}}))
  (excluded-tools [_] #{})
  (hooks [_]
    (if-let [svc (:svc @state)]
      {:repl/snapshot           (fn [] (supervisor/snapshot svc))
       :repl/doc                (fn [] (pool-doc svc))
       :repl/agent-doc          (fn [agent] (agent-doc svc agent))
       :repl/recent             (fn [n] (telemetry/recent (:bus svc) n))
       :repl/subscribe!         (fn [key f] (telemetry/subscribe! (:bus svc) key f))
       :repl/unsubscribe!       (fn [key] (telemetry/unsubscribe! (:bus svc) key))
       :repl/trace              (fn [query] (trace/select (:trace svc) query))
       :repl/trace-doc          (fn [query] (trace-doc svc query))
       :repl/trace-subscribe!   (fn [key f] (trace/subscribe! (:trace svc) key f))
       :repl/trace-unsubscribe! (fn [key] (trace/unsubscribe! (:trace svc) key))}
      {})))

(defn addon-ctor
  "Pure constructor resolved from the manifest."
  ([] (addon-ctor {}))
  ([seed] (->ReplAddon (or seed {}) machine-parts (atom {}))))
