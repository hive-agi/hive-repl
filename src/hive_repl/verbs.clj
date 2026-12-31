(ns hive-repl.verbs
  "The `repl` subdomain of the host's `code` tool: params to requests, the verb
   table, and answers as text. A verb is (fn [system params] -> Result text)."
  (:require [clojure.data.json :as json]
            [clojure.string :as str]
            [hive-addon.cli.response :as response]
            [hive-dsl.result :as r]
            [hive-repl.evals :as evals]
            [hive-repl.feed :as feed]
            [hive-repl.jvms :as jvms]
            [hive-repl.ports :as ports]
            [hive-repl.remote :as remote]
            [hive-repl.sessions :as sessions]
            [hive-repl.supervisor :as supervisor]
            [hive-repl.telemetry :as telemetry]
            [hive-repl.trace :as trace]
            [hive-repl.trace.file :as file]
            [hive-repl.trace.panel :as panel]
            [hive-repl.trace.view :as view]
            [hive-spi.resolve :as resolve]
            [hive-ttracking.trace.context :as ctx]))

(def subdomain "repl")

;; -----------------------------------------------------------------------------
;; Params
;; -----------------------------------------------------------------------------

(defn- text-of [v] (when-not (str/blank? (str v)) (str/trim (str v))))
(defn- int-of [v] (if (int? v) v (some-> (text-of v) parse-long)))
(defn- true-of [v] (contains? #{"true" "1" "yes"} (str/lower-case (str v))))

(defn- host-caller []
  (when-let [f (resolve/loaded-var 'hive-mcp.context.request/current-caller-id)] (f)))

(defn- list-of
  "V, or the list in it when a client sent its list as JSON text."
  [v]
  (or (when (and (string? v) (str/starts-with? (str/triml v) "["))
        (try (json/read-str v) (catch Exception _plain-text nil)))
      v))

(defn- words [opts]
  (map str (if (string? opts) (enumeration-seq (java.util.StringTokenizer. opts)) opts)))

(defn- jvm-extras
  "The clojure CLI options JVM-OPTS and EXTRA-ARGS ask for. A JVM option is
   given its -J; extra args, the name an editor's spawn uses, may also hold
   options of the CLI itself, which stay as they are."
  [jvm-opts extra-args]
  (into (mapv #(if (str/starts-with? % "-J") % (str "-J" %)) (words jvm-opts))
        (map #(if (re-find #"^-(X|D|-add-|-enable-)" %) (str "-J" %) %))
        (words extra-args)))

(defn- speaker
  "Who a request speaks as. The bare role \"coordinator\" is shared by every
   coordinator session, so it yields to the CALLER id."
  [agent caller]
  (if (and caller (contains? #{nil "coordinator"} agent)) caller agent))

(defn request
  "The service request PARAMS describe. Keys without a value are left out."
  [{:keys [session session_name name project_dir project-dir directory dir agent_id _caller_id
           port code ns timeout_ms exclusive force aliases jvm_opts extra_args heap jvm ttl_ms traceparent]}]
  (into {}
        (remove (comp nil? val))
        {:session    (or (text-of session) (text-of session_name))
         :name       (text-of name)
         :dir        (some text-of [project_dir project-dir directory dir])
         :agent      (speaker (text-of agent_id) (or (text-of _caller_id) (text-of (host-caller))))
         :port       (int-of port)
         :id         (text-of jvm)
         :code       code
         :ns         (text-of ns)
         :timeout-ms (int-of timeout_ms)
         :ttl-ms     (int-of ttl_ms)
         :exclusive? (when (true-of exclusive) true)
         :force?     (when (true-of force) true)
         :aliases    (jvms/alias-names (list-of aliases))
         :extras     (jvm-extras (list-of jvm_opts) (list-of extra_args))
         :heap       (text-of heap)
         :parent     (ctx/parse-traceparent traceparent)}))

(defn- named [req] (update req :agent #(or % "coordinator")))

;; -----------------------------------------------------------------------------
;; Verbs
;; -----------------------------------------------------------------------------

(defn- spawned [svc {:keys [session jvm reused?]}]
  (str "session " (:name session) " on " (if reused? "warm" "new") " JVM " (:id jvm)
       "\nport " (:port jvm) ", dir " (:dir jvm)
       (when (seq (:aliases jvm)) (str ", aliases " (str/join " " (:aliases jvm))))
       "\neval with: code repl eval session=" (:name session)
       (when-let [path (file/path-of (:transcripts svc) (:name session))]
         (str "\nwatch with: tail -F '" path "'"))))

(defn spawn [{:keys [svc]} params]
  (r/let-ok [res (sessions/spawn! svc (named (request params)))] (r/ok (spawned svc res))))

(defn attach [{:keys [svc]} params]
  (let [{:keys [port] :as req} (named (request params))]
    (if port
      (r/let-ok [res (sessions/connect! svc req)] (r/ok (spawned svc res)))
      (r/err :repl/no-port {:message "attach needs port"}))))

(defn- eval-req [{:keys [svc]} req]
  (r/let-ok [{:keys [ok? session jvm ms] :as answer} (evals/eval! svc req)]
    (let [body (str (remote/render answer) "\n[" (or session "temporary session") " on " jvm ", " ms " ms]")]
      (if ok? (r/ok body) (r/err :repl/eval-error {:message body})))))

(defn evaluate [system params] (eval-req system (request params)))

(defn load-file* [system {:keys [file file_path path] :as params}]
  (if-let [f (some text-of [file file_path path])]
    (eval-req system (assoc (request params) :code (remote/load-file-code f) :exclusive? true :kind :load-file))
    (r/err :repl/no-file {:message "load-file needs file"})))

(defn- needing-symbol [{:keys [symbol sym] :as params} f]
  (if-let [s (or (text-of symbol) (text-of sym))]
    (f (request params) s)
    (r/err :repl/no-symbol {:message "this verb needs symbol"})))

(defn- lookup [{:keys [svc]} req s]
  (r/let-ok [{:keys [info]} (evals/op! svc req {:op "lookup" :sym s :ns (:ns req "user")})]
    (if (seq info)
      (r/ok info)
      (r/err :repl/unknown-symbol {:message (str "no such var in " (:ns req "user") ": " s)}))))

(defn doc [system params]
  (needing-symbol params
                  (fn [req s]
                    (r/let-ok [{:keys [ns name arglists-str doc]} (lookup system req s)]
                      (r/ok (str (when ns (str ns "/")) name
                                 (when arglists-str (str "\n" arglists-str))
                                 "\n" (or doc "(no docstring)")))))))

(defn info [system params]
  (needing-symbol params
                  (fn [req s]
                    (r/let-ok [m (lookup system req s)]
                      (r/ok (str/join "\n" (for [[k v] (sort-by key m)] (str (name k) ": " v))))))))

(defn complete [{:keys [svc]} {:keys [prefix] :as params}]
  (let [req (request params)]
    (r/let-ok [{:keys [completions]} (evals/op! svc req {:op "completions" :prefix (str prefix)
                                                         :ns (:ns req "user")})]
      (r/ok (or (not-empty (str/join "\n" (map :candidate completions))) "(no completions)")))))

(defn apropos* [{:keys [svc]} {:keys [query pattern search] :as params}]
  (if-let [q (some text-of [query pattern search])]
    (r/let-ok [{:keys [ok? values] :as answer}
               (evals/eval! svc (assoc (dissoc (request params) :session :agent)
                                       :dir (or (:dir (request params))
                                                (get-in (sessions/jvm-of svc (request params)) [:ok :dir]))
                                       :code (remote/apropos-code q) :kind :tool))]
      (if ok?
        (r/ok (or (not-empty (str/join "\n" (remote/value [{:value (last values)}]))) "(nothing matches)"))
        (r/err :repl/eval-error {:message (remote/render answer)})))
    (r/err :repl/no-query {:message "apropos needs query"})))

(defn status [{:keys [svc]} _]
  (r/ok (feed/text (feed/pool-doc (supervisor/snapshot svc) []))))

(defn session-rows
  "One map per session: name, agent, JVM, port, directory, load and transcript."
  [{:keys [transcripts] :as svc}]
  (vec (for [j (:jvms (supervisor/snapshot svc)) s (:sessions j)]
         (cond-> {:name (:name s) :agent-id (:agent s) :jvm (:id j) :port (:port j) :pid (:pid j) :project-dir (:dir j)
                  :status "connected" :evals (:evals s)
                  :busy (boolean (some #(= (:name s) (:session %)) (:running j)))}
           transcripts (assoc :transcript (file/path-of transcripts (:name s)))))))

(defn list-sessions [{:keys [svc]} _]
  (r/ok (json/write-str (session-rows svc) :escape-slash false)))

(defn vitals [{:keys [svc] :as system} params]
  (let [req (request params)
        ids (if (some req [:id :session :port :dir])
              (r/let-ok [j (sessions/jvm-of svc req)] (r/ok [(:id j)]))
              (r/ok (mapv :id (filter #(= :ready (:status %)) (:jvms (supervisor/snapshot svc))))))]
    (r/let-ok [ids ids]
      (doseq [id ids] (supervisor/sample! svc id))
      (r/ok (feed/text (feed/pool-doc (update (supervisor/snapshot svc) :jvms
                                              (fn [js] (filterv #(some #{(:id %)} ids) js)))
                                      []))))))

(defn interrupt [{:keys [svc]} params]
  (r/let-ok [{:keys [interrupted]} (evals/interrupt! svc (named (request params)))]
    (r/ok (str "interrupted " interrupted " eval(s)"))))

(defn lease [{:keys [svc]} params]
  (r/let-ok [{:keys [jvm running]} (sessions/lease! svc (named (request params)))]
    (r/ok (str "leased " jvm
               (when (seq running) (str "; still running there: " (str/join ", " running)))))))

(defn release [{:keys [svc]} params]
  (r/let-ok [{:keys [jvm released?]} (sessions/release! svc (named (request params)))]
    (r/ok (if released? (str "released " jvm) (str "you hold no lease on " jvm)))))

(defn close [{:keys [svc]} params]
  (let [req (named (request params))]
    (r/let-ok [{:keys [closed jvm]} (sessions/close! svc (update req :session #(or % (:name req))))]
      (r/ok (str "closed " closed "; JVM " jvm " keeps running")))))

(defn stop [{:keys [svc]} params]
  (r/let-ok [{:keys [jvm stopped? standing]} (sessions/stop! svc (named (request params)))]
    (r/ok (cond stopped?              (str "stopped " jvm)
                (= :foreign standing) (str "let go of " jvm "; it was only attached and keeps running")
                :else                 (str "did not stop " jvm ": its process is not proven ours")))))

(defn feed-text [{:keys [svc]} {:keys [limit]}]
  (r/ok (feed/text (feed/pool-doc (supervisor/snapshot svc)
                                  (telemetry/recent (:bus svc) (or (int-of limit) 20))))))

(defn feed-open [{:keys [panel? refresh!]} _]
  (reset! panel? true)
  (refresh!)
  (r/ok "repl panel open"))

(defn feed-close [{:keys [panel?]} _]
  (reset! panel? false)
  (feed/close!)
  (r/ok "repl panel closed"))

(def brief-chars
  "Characters of code and of each part `log` answers, unless asked for all."
  2000)

(defn- log-query [{:keys [host]} {:keys [id agent query failed since limit] :as params}]
  (let [{:keys [session dir] jvm :id} (request params)]
    (into {}
          (remove (comp nil? val))
          {:id      (text-of id)
           :session session
           :agent   (text-of agent)
           :jvm     jvm
           :dir     (when dir (or (ports/project-root host dir) dir))
           :text    (text-of query)
           :failed? (when (true-of failed) true)
           :since   (int-of since)
           :limit   (some-> (int-of limit) (max 1))})))

(def ^:private trace-off (r/err :repl/trace-off {:message "the trace is off (:repl/trace? is false)"}))

(defn log [{{store :trace :as svc} :svc} {:keys [format full] :as params}]
  (if-not store
    trace-off
    (let [query (log-query svc params)
          {:keys [cursor total entries] :as page} (trace/select store query)
          entries (if (or (:id query) (true-of full)) entries (mapv #(trace/brief % brief-chars) entries))]
      (r/ok (if (= "json" (some-> (text-of format) str/lower-case))
              (json/write-str (assoc page :entries entries) :escape-slash false)
              (str (or (not-empty (view/text entries)) "(no evals)")
                   "\n[" (count entries) " of " total " evals; what follows: since=" cursor "]"))))))

(defn log-open [{:keys [svc panels]} params]
  (if-not (:trace svc)
    trace-off
    (let [id (panel/open! panels (dissoc (log-query svc params) :since)) to (feed/vessels)]
      (r/ok (str "live panel " (pr-str id)
                 (if (seq to)
                   (str " is sent to " (str/join ", " to) "; an editor started later shows it at the next eval")
                   " is on, but no vessel has registered a renderer yet"))))))

(defn log-close [{:keys [svc panels]} params]
  (let [ids (panel/close! panels (not-empty (dissoc (log-query svc params) :since)))]
    (r/ok (if (seq ids) (str "closed " (str/join ", " (map pr-str ids))) "no such panel is open"))))

(def target-params [:session :directory :port])

(def log-params [:session :agent :jvm :directory :query :failed :limit])

(def verbs
  "Verb -> {:run :doc :params}."
  {"spawn"      {:run spawn :doc "Your session on the warm JVM of directory; starts the JVM when none fits"
                 :params [:directory :name :aliases :jvm_opts :extra_args :heap]}
   "attach"     {:run attach :doc "Your session on an nREPL already listening on port; that JVM is never stopped by us"
                 :params [:port :directory :name]}
   "eval"       {:run evaluate :doc "Evaluate code in session, or in your session of directory; exclusive=true runs alone (reloads, tests)"
                 :params (into [:code :ns :timeout_ms :exclusive :traceparent] target-params)}
   "load-file"  {:run load-file* :doc "Load a file, alone in the JVM" :params (into [:file :traceparent] target-params)}
   "doc"        {:run doc :doc "Docstring of symbol" :params (into [:symbol :ns] target-params)}
   "info"       {:run info :doc "Metadata of symbol" :params (into [:symbol :ns] target-params)}
   "complete"   {:run complete :doc "Completions of prefix" :params (into [:prefix :ns] target-params)}
   "apropos"    {:run apropos* :doc "Vars whose name contains query" :params (into [:query] target-params)}
   "status"     {:run status :doc "Every JVM with its sessions, load and last vitals" :params []}
   "sessions"   {:run list-sessions :doc "Sessions as JSON" :params []}
   "vitals"     {:run vitals :doc "Fresh vitals of one JVM or of all" :params (into [:jvm] target-params)}
   "interrupt"  {:run interrupt :doc "Interrupt session's eval, or all of yours" :params [:session]}
   "lease"      {:run lease :doc "Keep other agents' evals out of a JVM for ttl_ms" :params (into [:jvm :ttl_ms] target-params)}
   "release"    {:run release :doc "Give your lease back" :params (into [:jvm] target-params)}
   "close"      {:run close :doc "Close your session; the JVM stays warm" :params [:session :force]}
   "stop"       {:run stop :doc "Stop a JVM we started; refused while others use it unless force" :params [:jvm :session :force]}
   "feed"       {:run feed-text :doc "The pool and its recent events as text" :params [:limit]}
   "feed open"  {:run feed-open :doc "Show the live repl panel in the running vessel" :params []}
   "feed close" {:run feed-close :doc "Close the live panel" :params []}
   "log"        {:run log :doc "What was evaluated and what came back, running evals too; anyone's, narrowed by the params. since=<cursor> reads on, id or full=true answers uncut, format=json as data"
                 :params (into [:id :since :full :format] log-params)}
   "log open"   {:run log-open :doc "Show those evals live in the running vessels" :params log-params}
   "log close"  {:run log-close :doc "Close that live panel, or all of them" :params log-params}})

;; -----------------------------------------------------------------------------
;; Dispatch
;; -----------------------------------------------------------------------------

(defn verb-of
  "COMMAND without its SUBDOMAIN word, in lower case; `help` when nothing is
   left."
  [subdomain command]
  (let [ws (map str/lower-case (enumeration-seq (java.util.StringTokenizer. (str command))))
        ws (if (= subdomain (first ws)) (rest ws) ws)]
    (if (seq ws) (str/join " " ws) "help")))

(defn help-text [subdomain table]
  (str subdomain " verbs:\n"
       (str/join "\n" (for [[k {:keys [doc params]}] (sort-by key table)]
                        (str "  " k (when (seq params) (str " [" (str/join " " (map name params)) "]"))
                             "\n      " doc)))))

(defn ->response [result]
  (if (r/err? result)
    (response/error (str (or (:message result) (pr-str result))))
    (response/text (:ok result))))

(defn dispatch
  "Run COMMAND of PARAMS against TABLE. Answers an MCP response."
  [system subdomain table {:keys [command] :as params}]
  (let [verb (verb-of subdomain command)]
    (->response
     (if-let [{:keys [run]} (get table verb)]
       (try (run system params)
            (catch Exception e
              (r/err :repl/handler-threw {:message (str subdomain " " verb " failed: " (ex-message e))})))
       (if (= "help" verb)
         (r/ok (help-text subdomain table))
         (r/err :repl/unknown-verb {:message (str "unknown " subdomain " verb " (pr-str verb) ". Known: "
                                                  (str/join ", " (sort (keys table))))}))))))

(def schema-ext
  "Params `repl` adds to the host tool's schema."
  (let [s (fn [type doc] {:type type :description (str "[repl] " doc)})]
    {"session"    (s "string" "session name, as `repl spawn` answered it")
     "code"       (s "string" "[eval] code to evaluate")
     "ns"         (s "string" "namespace to evaluate or look up in")
     "port"       (s "integer" "[attach|eval] port of an nREPL that already runs")
     "aliases"    {:type "array" :items {:type "string"}
                   :description "[repl spawn] deps.edn aliases; default: dev, test and nrepl where declared; [\"none\"] for none"}
     "jvm_opts"   {:type "array" :items {:type "string"} :description "[repl spawn] extra JVM options"}
     "extra_args" {:type "array" :items {:type "string"} :description "[repl spawn] extra clojure CLI args (-J-Xmx1g, -Srepro); a bare -X or -D option is given its -J"}
     "heap"       (s "string" "[spawn] heap cap, e.g. 1g")
     "timeout_ms" (s "integer" "[eval] interrupt after this long")
     "exclusive"  (s "boolean" "[eval] run while no other agent's eval does")
     "ttl_ms"     (s "integer" "[lease] how long the lease holds")
     "traceparent" (s "string" "[eval|load-file] W3C trace context of the span this eval belongs to")
     "jvm"        (s "string" "[vitals|lease|release|stop|log] JVM id from `repl status`")
     "agent"      (s "string" "[log] whose evals")
     "id"         (s "string" "[log] one eval, uncut")
     "since"      (s "integer" "[log] only what changed after this cursor, as the last `repl log` answered it")
     "failed"     (s "boolean" "[log] only evals that failed, timed out or were lost")
     "full"       (s "boolean" "[log] do not cut long code and output")
     "format"     (s "string" "[log] text (default) or json")
     "prefix"     (s "string" "[complete] text to complete")
     "force"      (s "boolean" "[close|stop] act although other agents are affected")}))

(defn contribution
  "What the host's `code` tool is handed for `repl`. Its :params say which
   arguments `repl` takes, so a caller can tell that it takes a traceparent."
  [system]
  {subdomain {:handler     (fn [params] (dispatch system subdomain verbs params))
              :params      schema-ext
              :description (str "Warm nREPLs with no editor: one JVM per worktree, one session per agent. Verbs: "
                                (str/join ", " (sort (keys verbs))) ".")}})
