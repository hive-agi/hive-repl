(ns hive-repl.cider
  "The pool where callers expect CIDER: an ICiderPort, and the `code cider`
   verbs. An editor that answers keeps both; the pool serves what names its own
   sessions, and everything while no editor answers."
  (:require [clojure.data.json :as json]
            [clojure.string :as str]
            [hive-addon.cli.response :as response]
            [hive-addon.registry.commands :as commands]
            [hive-repl.pool :as pool]
            [hive-repl.sessions :as sessions]
            [hive-repl.verbs :as verbs]
            [hive-spi.cider.ports :as cider]
            [hive-spi.cider.registry :as registry]))

(def port-key :hive-repl)
(def owner "hive.repl")
(def host-tool "code")
(def subdomain "cider")
(def probe-ttl-ms 15000)

(def table
  "The `code cider` verbs the pool can serve."
  (let [v verbs/verbs]
    {"eval"          (v "eval")
     "eval-session"  (v "eval")
     "eval-explicit" (v "eval")
     "load-file"     (v "load-file")
     "doc"           (v "doc")
     "info"          (v "info")
     "complete"      (v "complete")
     "apropos"       (v "apropos")
     "status"        (v "status")
     "sessions"      (v "sessions")
     "interrupt"     (v "interrupt")
     "spawn"         (v "spawn")
     "connect"       (v "attach")
     "kill-session"  (v "close")}))

(defn- run [system verb params]
  (let [res (verbs/dispatch system subdomain table (assoc params :command verb))]
    {:content [(dissoc res :isError)] :isError (boolean (:isError res))}))

(defn- close-mine! [{:keys [svc]} params]
  (if-let [agent (:agent (verbs/request params))]
    (let [closed (sessions/release-agent! svc agent "kill-all-sessions")]
      {:content [(response/text (str "closed " (count closed) " session(s) of " agent))] :isError false})
    {:content [(dissoc (response/error "kill-all-sessions needs agent_id: it closes that agent's sessions only")
                       :isError)]
     :isError true}))

(defn- in-own-session
  "PARAMS for an eval by its caller. A caller that names a session of another
   agent keeps that JVM and gets its own session there."
  [{:keys [svc]} params]
  (let [{:keys [session agent]} (verbs/request params)
        p @(:pool svc)
        s (when session (pool/session p session))]
    (if (and s agent (not= agent (:agent s)))
      (-> (dissoc params :session :session_name)
          (assoc :port (:port (pool/jvm p (:jvm s)))))
      params)))

(defrecord PoolPort [system]
  cider/ICiderPort
  (cider-eval [_ params] (run system "eval" (in-own-session system params)))
  (cider-doc [_ params] (run system "doc" params))
  (cider-info [_ params] (run system "info" params))
  (cider-complete [_ params] (run system "complete" params))
  (cider-apropos [_ params] (run system "apropos" params))
  (cider-status [_ params] (run system "status" params))
  (spawn-session [_ params] (run system "spawn" params))
  (connect-session [_ params] (run system "connect" params))
  (list-sessions [_ params] (run system "sessions" params))
  (kill-session [_ params] (run system "kill-session" params))
  (kill-all-sessions [_ params] (close-mine! system params))
  (ensure-connected [_ project-dir]
    (run system "spawn" {:project_dir project-dir})))

;; -----------------------------------------------------------------------------
;; Sharing the seat with an editor
;; -----------------------------------------------------------------------------

(defn- error-response? [res]
  (boolean (or (nil? res) (:isError res) (get-in res [:content 0 :isError]))))

(defn- answers? [editor]
  (try (not (error-response? (cider/cider-status editor {})))
       (catch Exception _unreachable false)))

(defn- ours?
  "Do PARAMS name a session or a port of the pool?"
  [{:keys [svc]} params]
  (let [{:keys [session name port]} (verbs/request params)
        p @(:pool svc)]
    (boolean (or (some #(pool/session p %) (remove nil? [session name]))
                 (and port (pool/jvm-on-port p port))))))

(defn- json-rows [res]
  (try (let [v (json/read-str (get-in res [:content 0 :text]))] (when (sequential? v) v))
       (catch Exception _not-json nil)))

(defn- both-lists
  "The editor's session list with the pool's appended, when both are JSON
   arrays; else the editor's answer."
  [editor-res pool-res]
  (let [a (json-rows editor-res) b (json-rows pool-res)]
    (if (and a (seq b))
      (assoc-in editor-res [:content 0 :text] (json/write-str (into (vec a) b) :escape-slash false))
      editor-res)))

(defn editor-probe
  "(fn [] editor-or-nil): the editor port EDITOR-REF holds when it answers. An
   answer is reused for `probe-ttl-ms`, counted by NOW."
  [editor-ref now]
  (let [seen (atom nil)]
    (fn []
      (when-let [editor @editor-ref]
        (let [{:keys [at port up?]} @seen t (now)]
          (if (and at (identical? port editor) (< (- t at) probe-ttl-ms))
            (when up? editor)
            (let [up? (answers? editor)]
              (reset! seen {:at t :port editor :up? up?})
              (when up? editor))))))))

(defrecord SharedPort [system pool-port editor]
  cider/ICiderPort
  (cider-eval [_ p] (cider/cider-eval (or (when-not (ours? system p) (editor)) pool-port) p))
  (cider-doc [_ p] (cider/cider-doc (or (when-not (ours? system p) (editor)) pool-port) p))
  (cider-info [_ p] (cider/cider-info (or (when-not (ours? system p) (editor)) pool-port) p))
  (cider-complete [_ p] (cider/cider-complete (or (when-not (ours? system p) (editor)) pool-port) p))
  (cider-apropos [_ p] (cider/cider-apropos (or (when-not (ours? system p) (editor)) pool-port) p))
  (cider-status [_ p] (cider/cider-status (or (editor) pool-port) p))
  (spawn-session [_ p] (cider/spawn-session (or (editor) pool-port) p))
  (connect-session [_ p] (cider/connect-session (or (when-not (ours? system p) (editor)) pool-port) p))
  (list-sessions [_ p]
    (if-let [e (editor)]
      (both-lists (cider/list-sessions e p) (cider/list-sessions pool-port p))
      (cider/list-sessions pool-port p)))
  (kill-session [_ p] (cider/kill-session (or (when-not (ours? system p) (editor)) pool-port) p))
  (kill-all-sessions [_ p] (cider/kill-all-sessions (or (editor) pool-port) p))
  (ensure-connected [_ dir] (cider/ensure-connected (or (editor) pool-port) dir)))

(defn- wrap-verbs
  "Middleware on `code cider`: the pool's table answers what names a pool
   session, and every verb while no editor answers."
  [system editor]
  (fn [next]
    (fn [params]
      (if (or (ours? system params) (nil? (editor)))
        (verbs/dispatch system subdomain table params)
        (next params)))))

(defn- pool-handler [system]
  (fn [params] (verbs/dispatch system subdomain table params)))

(defn- contributed? []
  (contains? (commands/get-commands host-tool) subdomain))

(defn ensure!
  "Take the seats MODE allows and that are free or changed hands since the last
   call. SEAT is the value `seat` made."
  [{:keys [mode pool-port shared editor-ref system]}]
  (when (not= :never mode)
    (let [current (:default (registry/registered-ports))]
      (when-not (identical? current shared)
        (reset! editor-ref (when-not (identical? current pool-port) current))
        (registry/set-port! shared)))
    (when-not (contributed?)
      (commands/contribute! host-tool :hive-repl/cider
                            {subdomain {:handler     (pool-handler system)
                                        :description "CIDER verbs served by the hive-repl pool; no editor needed."}})))
  nil)

(defn seat
  "The pool's place at the CIDER table for SYSTEM: MODE is :fallback, :always
   or :never. Nothing is registered before `take!`."
  [system mode now]
  (let [editor-ref (atom nil)
        probe      (if (= :always mode) (constantly nil) (editor-probe editor-ref now))
        pool-port  (->PoolPort system)]
    {:system system :mode mode :editor-ref editor-ref :probe probe :pool-port pool-port
     :shared (->SharedPort system pool-port probe)}))

(defn take!
  "Register SEAT: the pool under its own key always, and by its mode the
   :default port and the `code cider` verbs."
  [{:keys [system mode probe pool-port] :as seat}]
  (registry/register-port! port-key pool-port)
  (when (not= :never mode)
    (ensure! seat)
    (commands/around! host-tool [subdomain] {:owner owner :wrap (wrap-verbs system probe)}))
  nil)

(defn leave!
  "Give the seats back to the editor port that was there."
  [{:keys [shared editor-ref]}]
  (commands/prune! host-tool [subdomain] owner)
  (commands/retract! host-tool :hive-repl/cider)
  (when (identical? shared (:default (registry/registered-ports)))
    (if-let [editor @editor-ref]
      (registry/set-port! editor)
      (registry/unregister-port! :default)))
  (registry/unregister-port! port-key)
  nil)
