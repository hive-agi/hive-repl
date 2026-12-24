(ns hive-repl.runtime
  "The running multiplexer's state and its connections. The other service
   namespaces (jvms, sessions, evals, vitals, supervisor) build on it."
  (:require [clojure.string :as str]
            [hive-dsl.result :as r]
            [hive-repl.pool :as pool]
            [hive-repl.ports :as ports]
            [hive-repl.remote :as remote]
            [hive-repl.telemetry :as telemetry]
            [hive-repl.trace :as trace]))

(def loopback "127.0.0.1")
(def tooling-timeout-ms 10000)

(defn service
  "A service over its ports. PARTS :config :launcher :wire :host :ledger :bus,
   :transcripts when evals are also written to files, and :exporter when they
   are also sent out as spans."
  [{:keys [config] :as parts}]
  (merge parts {:pool     (atom pool/empty-pool)
                :trace    (trace/from-config config)
                :launches (atom {})
                :conns    (atom {})
                :vitals   (atom {})
                :waiting  (atom {})
                :closed?  (atom false)}))

(defn now [{:keys [host]}] (ports/now host))

(defn decide!
  "Apply transition F (pool -> [pool' answer]) atomically. Answers its answer."
  [{:keys [pool]} f]
  (loop []
    (let [before @pool [after answer] (f before)]
      (if (compare-and-set! pool before after) answer (recur)))))

(defn emit! [{:keys [bus] :as svc} type event]
  (telemetry/emit! bus (assoc event :type type :at (now svc))))

(defn save!
  "Write our JVMs to the ledger."
  [{:keys [ledger pool]}]
  (ports/save-jvms! ledger (filterv #(and (:owned? %) (:port %)) (vals (:jvms @pool)))))

(defn describe-jvms [{:keys [pool]}]
  (str/join "; " (for [{:keys [id dir status]} (sort-by :id (vals (:jvms @pool)))]
                   (str id " (" dir ", " (name status) ")"))))

;; -----------------------------------------------------------------------------
;; Connections
;; -----------------------------------------------------------------------------

(defn clone!
  "A new nREPL session on CONN. ok its wire id."
  [{:keys [wire]} conn]
  (r/let-ok [{:keys [responses]} (ports/request! wire conn {:op "clone"} {:timeout-ms tooling-timeout-ms})]
    (if-let [id (some :new-session responses)]
      (r/ok id)
      (r/err :repl/no-session {:message "the nREPL opened no session"}))))

(defn tool-eval!
  "Evaluate CODE in LINK's tooling session. ok its value as EDN."
  [{:keys [wire]} {:keys [conn tooling]} code]
  (r/let-ok [{:keys [responses done?]} (ports/request! wire conn {:op "eval" :code code :session tooling}
                                                       {:timeout-ms tooling-timeout-ms})]
    (if done?
      (r/ok (remote/value responses))
      (r/err :repl/unresponsive {:message "the JVM did not answer its tooling session"}))))

(defn connect!
  "Open a connection to PORT and learn who answers there. ok a link
   {:conn :tooling :dir :id :pid}."
  [{:keys [wire] :as svc} port]
  (r/let-ok [conn (ports/open! wire loopback port)]
    (let [res (r/let-ok [tooling (clone! svc conn)
                         who     (tool-eval! svc {:conn conn :tooling tooling} remote/identity-code)]
                (if (and (vector? who) (string? (first who)))
                  (let [[dir id pid] who]
                    (r/ok {:conn conn :tooling tooling :dir dir :id id :pid pid}))
                  (r/err :repl/unidentified {:message (str "the nREPL on port " port
                                                           " did not say which directory it runs in")})))]
      (when (r/err? res) (ports/close! wire conn))
      res)))

(defn disconnect!
  "Close JVM ID's connection and forget its vitals."
  [{:keys [conns wire vitals]} id]
  (when-let [{:keys [conn]} (get @conns id)]
    (swap! conns dissoc id)
    (ports/close! wire conn))
  (swap! vitals dissoc id)
  nil)

(defn- same-process? [old new]
  (= (select-keys old [:dir :id :pid]) (select-keys new [:dir :id :pid])))

(defn link-of
  "The open link of JVM ID, reopened when its socket broke while the same
   process still answers."
  [{:keys [conns pool wire] :as svc} id]
  (let [live #(let [l (get @conns id)] (when (and l (ports/open? wire (:conn l))) l))
        lost (r/err :repl/not-connected {:message (str "JVM " id " has no open connection")})]
    (if-let [l (live)]
      (r/ok l)
      (locking conns
        (let [old (get @conns id) port (:port (pool/jvm @pool id))]
          (cond
            (live)                      (r/ok (live))
            (or (nil? old) (nil? port)) lost
            :else
            (r/let-ok [fresh (connect! svc port)]
              (if (same-process? old fresh)
                (do (swap! conns assoc id fresh) (r/ok fresh))
                (do (ports/close! wire (:conn fresh)) lost)))))))))
