(ns hive-repl.sessions
  "Agents' sessions and leases on pooled JVMs."
  (:require [clojure.string :as str]
            [hive-dsl.result :as r]
            [hive-repl.jvms :as jvms]
            [hive-repl.pool :as pool]
            [hive-repl.ports :as ports]
            [hive-repl.runtime :as rt]))

(defn close-wire-session! [{:keys [wire conns]} {:keys [jvm wire-id]}]
  (when-let [{:keys [conn]} (get @conns jvm)]
    (ports/request! wire conn {:op "close" :session wire-id} {:timeout-ms rt/tooling-timeout-ms}))
  nil)

(defn- existing [pool-state id agent nm]
  (if nm
    (let [s (pool/session pool-state nm)]
      (when (= [id agent] [(:jvm s) (:agent s)]) s))
    (pool/session-for pool-state agent id)))

(defn open!
  "AGENT's session on JVM J: the one it has, or a new one named NM (default
   <agent>@<directory>). A name in use elsewhere is refused."
  [{:keys [pool] :as svc} {:keys [id] :as j} agent nm]
  (if-let [mine (existing @pool id agent nm)]
    (r/ok mine)
    (r/let-ok [link    (rt/link-of svc id)
               wire-id (rt/clone! svc (:conn link))]
      (let [t      (rt/now svc)
            answer (rt/decide! svc
                               (fn [p]
                                 (if-let [mine (existing p id agent nm)]
                                   [p {:mine mine}]
                                   (let [s {:name (or nm (pool/default-session-name p agent j))
                                            :jvm id :agent agent :wire-id wire-id
                                            :opened-at t :last-used-at t :evals 0}
                                         [p' a] (pool/put-session p s)]
                                     [p' (assoc a :session s)]))))]
        (if (:ok? answer)
          (let [s (:session answer)]
            (rt/emit! svc :session-opened {:jvm id :dir (:dir j) :agent agent :session (:name s)})
            (r/ok s))
          (do
            (close-wire-session! svc {:jvm id :wire-id wire-id})
            (cond
              (:mine answer) (r/ok (:mine answer))
              (:taken-by answer)
              (let [by (:taken-by answer)]
                (r/err :repl/name-taken {:message (str "refused: session " (:name by) " belongs to "
                                                       (:agent by) " on " (:jvm by))}))
              :else (r/err :repl/unknown-jvm {:message (str "JVM " id " is gone")}))))))))

(defn- opened [svc j {:keys [agent name]}]
  (r/let-ok [s (open! svc j agent name)]
    (r/ok {:session s :jvm (dissoc j :reused?) :reused? (:reused? j)})))

(defn spawn!
  "A session for REQ's :agent on the warm JVM of :dir. ok {:session :jvm
   :reused?}."
  [svc req]
  (r/let-ok [j (jvms/acquire! svc req)] (opened svc j req)))

(defn connect!
  "A session for REQ's :agent on the nREPL already listening on :port."
  [svc req]
  (r/let-ok [j (jvms/attach! svc req)] (opened svc j req)))

(defn close!
  "Close :session of :agent. Another agent's session needs :force?."
  [{:keys [pool] :as svc} {:keys [session agent force?]}]
  (let [s (pool/session @pool session)]
    (cond
      (nil? s) (r/err :repl/unknown-session {:message (str "unknown session " (pr-str session))})
      (and (not= agent (:agent s)) (not force?))
      (r/err :repl/not-yours {:message (str "refused: session " session " belongs to " (:agent s)
                                            "; pass force to close it")})
      :else (do (swap! pool pool/drop-session session)
                (close-wire-session! svc s)
                (rt/emit! svc :session-closed {:jvm (:jvm s) :agent (:agent s) :session session})
                (r/ok {:closed session :jvm (:jvm s)})))))

(defn release-agent!
  "Close every session and lease of AGENT. Its JVMs keep running. Answers the
   closed names."
  [svc agent reason]
  (let [gone (rt/decide! svc #(pool/release-agent % agent))]
    (doseq [s gone]
      (close-wire-session! svc s)
      (rt/emit! svc :session-closed {:jvm (:jvm s) :agent agent :session (:name s) :reason reason}))
    (mapv :name gone)))

(defn stop!
  "Stop JVM :id, or the JVM of :session. Refused while other agents hold
   sessions on it or run code in it, unless :force?. A JVM we only attached to
   is let go, never stopped."
  [{:keys [pool] :as svc} {:keys [id session agent force?]}]
  (let [p      @pool
        j      (pool/jvm p (or id (:jvm (pool/session p session))))
        others (when j
                 (->> (concat (map :agent (pool/sessions-of p (:id j)))
                              (pool/others-running p (:id j) agent))
                      (remove #{agent}) distinct sort))]
    (cond
      (nil? j)
      (r/err :repl/unknown-jvm {:message (str "unknown JVM " (pr-str (or id session)) ". Known: "
                                              (or (not-empty (rt/describe-jvms svc)) "(none)"))})
      (not= :ready (:status j))
      (r/err :repl/not-ready {:message (str "JVM " (:id j) " is " (name (:status j)))})
      (and (seq others) (not force?))
      (r/err :repl/in-use {:message (str "refused: " (str/join ", " others) " also use " (:id j)
                                         "; close your session instead, or pass force")})
      :else (r/let-ok [res (jvms/stop-jvm! svc j (str "stopped by " (or agent "anonymous")))]
              (r/ok (assoc res :jvm (:id j)))))))

;; -----------------------------------------------------------------------------
;; Leases
;; -----------------------------------------------------------------------------

(defn jvm-of
  "The running JVM a request names: by :id, :session, :port or its :dir."
  [{:keys [pool host]} {:keys [id session port dir]}]
  (let [p @pool
        j (cond
            id      (pool/jvm p id)
            session (pool/jvm p (:jvm (pool/session p session)))
            port    (pool/jvm-on-port p port)
            dir     (when-let [root (ports/project-root host dir)]
                      (->> (vals (:jvms p))
                           (filter #(and (= root (:dir %)) (= :ready (:status %))))
                           (sort-by :last-used-at) last)))]
    (if j
      (r/ok j)
      (r/err :repl/unknown-jvm {:message (str "no running REPL matches " (pr-str (or id session port dir)))}))))

(defn lease!
  "Lease the JVM REQ names to :agent for :ttl-ms."
  [{:keys [config pool] :as svc} {:keys [agent ttl-ms] :as req}]
  (r/let-ok [{:keys [id dir]} (jvm-of svc req)]
    (let [a (rt/decide! svc #(pool/take-lease % id agent (rt/now svc) (or ttl-ms (:repl/lease-ms config))))]
      (cond
        (:ok? a)   (do (rt/emit! svc :lease-taken {:jvm id :dir dir :agent agent})
                       (r/ok (assoc a :jvm id :running (pool/others-running @pool id agent))))
        (:gone? a) (r/err :repl/unknown-jvm {:message (str "JVM " id " is gone")})
        :else      (r/err :repl/leased {:message (str "refused: " (:blocked-by a)
                                                      " holds the lease on " id)})))))

(defn release!
  "Give back :agent's lease on the JVM REQ names."
  [svc {:keys [agent] :as req}]
  (r/let-ok [{:keys [id dir]} (jvm-of svc req)]
    (let [a (rt/decide! svc #(pool/release-lease % id agent))]
      (when (:released? a) (rt/emit! svc :lease-released {:jvm id :dir dir :agent agent}))
      (r/ok (assoc a :jvm id)))))
