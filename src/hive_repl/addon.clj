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
            [hive-repl.verbs :as verbs]
            [hive-repl.wire :as wire]
            [taoensso.timbre :as log]))

(def addon-id "hive.repl")
(def addon-key :hive-repl)
(def host-tool "code")

(defn machine-parts
  "The service's ports over this machine."
  [config]
  (let [dir (or (:repl/state-dir config) (host/default-state-dir))]
    {:config   config
     :launcher (process/launcher config (str (io/file dir "logs")))
     :wire     (wire/wire)
     :host     (host/machine)
     :ledger   (host/ledger dir)
     :bus      (telemetry/bus (:repl/events-max config) telemetry/host-sinks)}))

(defn- pool-doc [svc]
  (feed/pool-doc (supervisor/snapshot svc) (telemetry/recent (:bus svc) 20)))

(defn- agent-doc [svc agent]
  (feed/agent-doc (supervisor/snapshot svc)
                  (telemetry/recent (:bus svc) 20 #(= agent (:agent %))) agent))

(declare stop!)

(defn start!
  "A running system over PARTS: JVMs adopted, verbs contributed, supervisor on.
   A start that throws leaves nothing registered or running."
  [{:keys [config] :as parts}]
  (let [svc      (rt/service parts)
        panel?   (atom (:repl/panel? config))
        refresh! (fn [] (when @panel? (feed/show! (pool-doc svc))))
        system   {:svc svc :panel? panel? :refresh! refresh!}
        seat     (cider/seat system (:repl/cider config) #(rt/now svc))
        system   (assoc system :seat seat)]
    (try
      (let [adopted (jvms/adopt! svc)]
        (commands/contribute! host-tool addon-key (verbs/contribution system))
        (cider/take! seat)
        (assoc system
               :adopted adopted
               :loop (supervisor/start-loop! svc (fn [_] (cider/ensure! seat) (refresh!)))))
      (catch Exception e
        (stop! system)
        (throw e)))))

(defn stop! [{:keys [svc seat panel?] :as system}]
  (supervisor/stop-loop! (:loop system))
  (cider/leave! seat)
  (commands/retract! host-tool addon-key)
  (when @panel? (feed/close!))
  (supervisor/shutdown! svc)
  nil)

(defn- health-of [{:keys [svc]}]
  (let [{:keys [jvms]} (supervisor/snapshot svc)]
    {:status  :ok
     :details {:jvms     (mapv #(select-keys % [:id :dir :port :status :owned?]) jvms)
               :sessions (count (mapcat :sessions jvms))}}))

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
      {:repl/snapshot     (fn [] (supervisor/snapshot svc))
       :repl/doc          (fn [] (pool-doc svc))
       :repl/agent-doc    (fn [agent] (agent-doc svc agent))
       :repl/recent       (fn [n] (telemetry/recent (:bus svc) n))
       :repl/subscribe!   (fn [key f] (telemetry/subscribe! (:bus svc) key f))
       :repl/unsubscribe! (fn [key] (telemetry/unsubscribe! (:bus svc) key))}
      {})))

(defn addon-ctor
  "Pure constructor resolved from the manifest."
  ([] (addon-ctor {}))
  ([seed] (->ReplAddon (or seed {}) machine-parts (atom {}))))
