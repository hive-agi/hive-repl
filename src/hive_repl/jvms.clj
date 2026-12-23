(ns hive-repl.jvms
  "The life of a pooled JVM: found or started, attached, adopted, stopped."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [hive-dsl.result :as r]
            [hive-repl.pool :as pool]
            [hive-repl.ports :as ports]
            [hive-repl.remote :as remote]
            [hive-repl.runtime :as rt]))

;; -----------------------------------------------------------------------------
;; Stopping
;; -----------------------------------------------------------------------------

(defn- forget! [{:keys [host pool] :as svc} {:keys [id dir port owned?]} type reason]
  (swap! pool pool/drop-jvm id)
  (rt/disconnect! svc id)
  (when (and owned? dir port) (ports/retract-port! host dir port))
  (rt/save! svc)
  (rt/emit! svc type {:jvm id :dir dir :reason reason}))

(defn stop-jvm!
  "Stop JVM J when we own it, else only let it go. ok the launcher's answer."
  [{:keys [launcher pool] :as svc} {:keys [id owned?] :as j} reason]
  (swap! pool (fn [p] (cond-> p (pool/jvm p id) (assoc-in [:jvms id :status] :stopping))))
  (let [res (if owned? (ports/stop! launcher j) (r/ok {:stopped? false :standing :foreign}))]
    (forget! svc j :jvm-stopped reason)
    res))

(defn note-death!
  "Drop JVM ID when its process is gone. True when it was."
  [{:keys [launcher pool wire conns] :as svc} id]
  (let [j (pool/jvm @pool id)]
    (when (and j (= :ready (:status j))
               (if (:owned? j)
                 (= :gone (ports/standing launcher j))
                 (not (ports/open? wire (:conn (get @conns id))))))
      (forget! svc j :jvm-died "the process ended")
      true)))

(defn stop-idle!
  "Stop our JVMs nobody used for the configured time."
  [{:keys [config] :as svc}]
  (doseq [j (rt/decide! svc #(pool/retire-idle % (rt/now svc) (:repl/idle-ms config)))]
    (stop-jvm! svc j "idle")))

;; -----------------------------------------------------------------------------
;; Finding or starting
;; -----------------------------------------------------------------------------

(def default-aliases ["dev" "test" "nrepl"])

(defn alias-names
  "Alias names in ALIASES: a list of names or keywords, or one string with
   names set apart by spaces, commas or colons."
  [aliases]
  (->> (if (string? aliases) [aliases] aliases)
       (mapcat (fn [a]
                 (-> (if (keyword? a) (subs (str a) 1) (str a))
                     (str/replace \, \space)
                     (str/replace \: \space)
                     (str/trim)
                     (->> (partition-by #(Character/isWhitespace ^char %))
                          (map #(apply str %))))))
       (remove str/blank?)
       vec))

(defn request-key
  "The pool key of a request for ROOT: named aliases, else those of
   `default-aliases` the project declares; [\"none\"] asks for none."
  [{:keys [host]} root {:keys [aliases extras]}]
  (let [{:keys [hash] declared :aliases} (ports/project-deps host root)
        named (alias-names aliases)]
    {:dir       root
     :aliases   (cond
                  (= ["none"] named) []
                  (seq named)        named
                  :else              (filterv (or declared #{}) default-aliases))
     :deps-hash hash
     :extras    (vec extras)}))

(defn- room-for-heap [{:keys [host config]}]
  (let [free (ports/free-mb host) floor (:repl/min-free-mb config)]
    (when (and free (< free floor))
      (r/err :repl/low-memory {:message (str "refused: " free " MB of memory is available and "
                                             floor " MB must stay free. Stop a REPL first.")}))))

(defn- start-and-verify!
  "ok [jvm link] of the started JVM, once it proved to be the one we asked for."
  [{:keys [launcher wire] :as svc} {:keys [id dir] :as j}]
  (r/let-ok [up (ports/launch! launcher j)]
    (let [j (merge j up) link (rt/connect! svc (:port up)) who (:ok link)]
      (cond
        (r/err? link)
        (do (ports/stop! launcher j) link)

        (not= [id dir] [(:id who) (:dir who)])
        (do (ports/close! wire (:conn who))
            (ports/stop! launcher j)
            (r/err :repl/wrong-process {:message (str "port " (:port up) " is answered by the REPL of "
                                                      (:dir who) ", not " dir)}))

        :else (r/ok [j who])))))

(defn- launch! [{:keys [host pool conns] :as svc} {:keys [id dir] :as j} agent]
  (let [started (rt/now svc)
        took    #(- (rt/now svc) started)]
    (rt/emit! svc :jvm-starting {:jvm id :dir dir :agent agent})
    (let [res (or (room-for-heap svc) (start-and-verify! svc j))]
      (if (r/err? res)
        (do (swap! pool pool/drop-jvm id)
            (rt/emit! svc :jvm-failed {:jvm id :dir dir :agent agent :outcome :error :ms (took)
                                       :reason (first (str/split-lines (str (:message res))))})
            res)
        (let [[j link] (:ok res)
              ready (assoc j :status :ready :last-used-at (rt/now svc)
                           :published? (boolean (ports/publish-port! host dir (:port j))))]
          (swap! conns assoc id link)
          (swap! pool pool/put-jvm ready)
          (rt/save! svc)
          (rt/emit! svc :jvm-ready {:jvm id :dir dir :agent agent :outcome :ok :ms (took)})
          (r/ok ready))))))

(defn- run-launch!
  "Launch J and hand the outcome to everyone waiting on DONE."
  [{:keys [pool launches] :as svc} {:keys [id] :as j} agent done]
  (let [res (try (launch! svc j agent)
                 (catch Exception e
                   (swap! pool pool/drop-jvm id)
                   (r/err :repl/launch-failed {:message (str "launch failed: " (ex-message e))})))]
    (deliver done res)
    (swap! launches dissoc id)
    res))

(defn- await-launch! [{:keys [launches pool config]} id]
  (if-let [p (get @launches id)]
    (deref p (+ 10000 (:repl/launch-timeout-ms config))
           (r/err :repl/launch-timeout {:message (str "JVM " id " is still starting")}))
    (if-let [j (pool/jvm @pool id)]
      (r/ok j)
      (r/err :repl/launch-failed {:message (str "JVM " id " did not start")}))))

(defn- dir-name [dir] (.getName (io/file dir)))

(defn- admit! [{:keys [config closed?] :as svc} id key heap]
  (if @closed?
    {:decision :closed}
    (rt/decide! svc #(pool/admit % {:id id :key key :dir (:dir key) :aliases (:aliases key)
                                    :extras (:extras key) :heap (or heap (:repl/heap config))
                                    :owned? true :started-at (rt/now svc) :last-used-at 0
                                    :status :starting}
                                 {:max-jvms (:repl/max-jvms config)
                                  :grace-ms (:repl/evict-grace-ms config)}
                                 (rt/now svc)))))

(defn acquire!
  "The warm JVM for REQ {:dir :aliases :extras :heap :agent}, started when none
   fits. ok the JVM with :reused? set. Concurrent requests for one key share
   one start."
  [{:keys [host pool launches] :as svc} {:keys [dir heap agent] :as req}]
  (if-let [root (ports/project-root host dir)]
    (let [key  (request-key svc root req)
          _    (when-let [hit (pool/jvm-for-key @pool key)] (note-death! svc (:id hit)))
          id   (str (dir-name root) "-" (subs (str (random-uuid)) 0 8))
          done (promise)
          _    (swap! launches assoc id done)
          {:keys [decision evict] :as answer} (admit! svc id key heap)]
      (when (not= :spawn decision) (swap! launches dissoc id))
      (case decision
        :closed (r/err :repl/closed {:message "the REPL service is shut down"})
        :reuse  (r/let-ok [j (await-launch! svc (:id answer))] (r/ok (assoc j :reused? true)))
        :refuse (r/err :repl/pool-full
                       {:message (str "refused: " (count (:jvms answer)) " REPL JVMs run and none is idle: "
                                      (rt/describe-jvms svc) ". Stop one with `repl stop`.")})
        :spawn  (do (when evict
                      (stop-jvm! svc (pool/jvm @pool evict) "evicted for room"))
                    (r/let-ok [j (run-launch! svc (pool/jvm @pool id) agent done)]
                      (r/ok (assoc j :reused? false))))))
    (r/err :repl/no-directory {:message (str "not an existing directory: " (pr-str dir))})))

;; -----------------------------------------------------------------------------
;; Attaching and adopting
;; -----------------------------------------------------------------------------

(defn- wrong-project [port actual root]
  (r/err :repl/wrong-project
         {:message (str "refused: port " port " serves " actual ", not " root)}))

(defn- join-foreign! [{:keys [host pool conns wire] :as svc} port root]
  (r/let-ok [link (rt/connect! svc port)]
    (let [actual (or (ports/project-root host (:dir link)) (:dir link))]
      (if (and root (not= root actual))
        (do (ports/close! wire (:conn link))
            (wrong-project port actual root))
        (let [id (str (dir-name actual) "-port-" port)
              j  {:id id :dir actual :aliases [] :port port :pid (:pid link) :owned? false
                  :status :ready :started-at (rt/now svc) :last-used-at (rt/now svc)}]
          (swap! conns assoc id link)
          (swap! pool pool/put-jvm j)
          (rt/emit! svc :jvm-ready {:jvm id :dir actual :reason "attached"})
          (r/ok (assoc j :reused? false)))))))

(defn attach!
  "Join the nREPL already listening on PORT without owning it. With DIR, the
   server must run in that project. A forbidden port is refused before any
   connection."
  [{:keys [host config pool closed?] :as svc} {:keys [port dir] :as req}]
  (let [root  (when dir (ports/project-root host dir))
        known (pool/jvm-on-port @pool port)]
    (cond
      (contains? (:repl/forbidden-ports config) port)
      (r/err :repl/forbidden-port {:message (str "refused: port " port " belongs to the operator's runtime")})

      @closed? (r/err :repl/closed {:message "the REPL service is shut down"})

      (and dir (nil? root))
      (r/err :repl/no-directory {:message (str "not an existing directory: " (pr-str dir))})

      (and known (not (note-death! svc (:id known))))
      (if (and root (not= root (:dir known)))
        (wrong-project port (:dir known) root)
        (r/ok (assoc known :reused? true)))

      :else
      (locking pool
        (if (pool/jvm-on-port @pool port)
          (attach! svc req)
          (join-foreign! svc port root))))))

(defn adopt!
  "Take back the JVMs a previous host left running: those proven ours that
   still answer as themselves. Ours that no longer answer are stopped; nothing
   unproven is signalled. Answers the adopted ids."
  [{:keys [ledger launcher pool conns wire] :as svc}]
  (let [take-back
        (fn [{:keys [id dir port] :as j}]
          (when (and id port (= :ours (ports/standing launcher j)))
            (let [link (rt/connect! svc port)]
              (if (and (= id (:id (:ok link)))
                       (r/ok? (rt/tool-eval! svc (:ok link)
                                             (remote/claim-code (.pid (java.lang.ProcessHandle/current))))))
                (do (swap! conns assoc id (:ok link))
                    (swap! pool pool/put-jvm (assoc j :status :ready :owned? true
                                                    :last-used-at (rt/now svc)))
                    (rt/emit! svc :jvm-adopted {:jvm id :dir dir})
                    id)
                (do (when (r/ok? link) (ports/close! wire (:conn (:ok link))))
                    (ports/stop! launcher j)
                    nil)))))
        adopted (vec (keep take-back (ports/load-jvms ledger)))]
    (rt/save! svc)
    adopted))
