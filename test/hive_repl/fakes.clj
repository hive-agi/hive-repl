(ns hive-repl.fakes
  "In-memory ports. WORLD is one atom: clock, processes by port, port files,
   dead owners and a log of effects."
  (:require [clojure.string :as str]
            [hive-dsl.result :as r]
            [hive-repl.config :as config]
            [hive-repl.ports :as ports]
            [hive-repl.remote :as remote]
            [hive-repl.runtime :as rt]
            [hive-repl.telemetry :as telemetry]))

(defn world [& [overrides]]
  (atom (merge {:clock 1000 :next-port 40000 :procs {} :files {} :dead #{} :free 8000
                :deps {} :log [] :launch-ms 0 :ledger []}
               overrides)))

(defn log! [w & entry] (swap! w update :log conj (vec entry)))
(defn logged [w kind] (filterv #(= kind (first %)) (:log @w)))

(defn listen!
  "A process answering on PORT in DIR that nobody here started."
  [w port dir]
  (swap! w assoc-in [:procs port] {:pid (+ 5000 port) :dir dir :id nil :alive? true}))

(defn kill! [w port] (swap! w assoc-in [:procs port :alive?] false))

(defrecord FakeLauncher [w]
  ports/ILauncher
  (launch! [_ {:keys [id dir]}]
    (log! w :launch id dir)
    (Thread/sleep (long (:launch-ms @w)))
    (if-let [e (:launch-error @w)]
      e
      (let [port (:next-port (swap! w update :next-port inc))]
        (swap! w assoc-in [:procs port]
               {:pid port :dir (get @w :answers-from dir) :id id :alive? true})
        (r/ok {:port port :pid port :proc-start 1 :log "log"}))))
  (standing [_ {:keys [id port]}]
    (let [p (get-in @w [:procs port])]
      (cond (not (:alive? p)) :gone (= id (:id p)) :ours :else :unproven)))
  (stop! [this {:keys [port id] :as j}]
    (let [s (ports/standing this j)]
      (when (= :ours s) (log! w :stop id) (kill! w port))
      (r/ok {:stopped? (contains? #{:ours :gone} s) :standing s}))))

(defn- run-code [w port code]
  (cond
    (= remote/identity-code code)
    (let [{:keys [dir id pid]} (get-in @w [:procs port])] [{:value (pr-str [dir id pid])}])
    (= remote/vitals-code code)
    [{:value (pr-str {:heap-used-mb 10 :heap-max-mb 100 :non-heap-mb 5 :gc-count 1 :gc-ms 2
                      :threads 9 :classes 100 :cpu-ms 50 :uptime-ms (:clock @w)})}]
    (= "(boom)" code) [{:err "Boom\n"} {:ex "class Boom" :status ["eval-error"]}]
    (str/starts-with? code "block") (do (deref (get-in @w [:gates code]) 5000 nil) [{:value ":unblocked"}])
    (str/starts-with? code "stream") (lazy-cat [{:out "one\n"}]
                                               (do (deref (get-in @w [:gates code]) 5000 nil)
                                                   [{:out "two\n"} {:value ":streamed" :ns "app.core"}]))
    (= "(throw-in-wire)" code) (throw (ex-info "wire broke" {}))
    :else [{:value code :ns "user"}]))

(defrecord FakeWire [w]
  ports/IWire
  (open! [_ _ port]
    (log! w :open port)
    (if (get-in @w [:procs port :alive?])
      (r/ok {:port port :open? (atom true)})
      (r/err :repl/unreachable {:message "nobody there"})))
  (open? [_ {:keys [port open?]}]
    (boolean (and open? @open? (get-in @w [:procs port :alive?]))))
  (request! [_ {:keys [port]} {:keys [op code session interrupt-id]} {:keys [on-message]}]
    (if-not (get-in @w [:procs port :alive?])
      (r/err :repl/connection-lost {:message "lost"})
      (case op
        "clone"     (r/ok {:done? true :responses [{:new-session (str (random-uuid)) :status ["done"]}]})
        "eval"      (do (log! w :eval session code)
                        (r/ok {:done? true
                               :responses (reduce (fn [seen msg] (when on-message (on-message msg)) (conj seen msg))
                                                  [] (concat (run-code w port code) [{:status ["done"]}]))}))
        "interrupt" (do (log! w :interrupt session interrupt-id) (r/ok {:done? true :responses []}))
        "close"     (do (log! w :close session) (r/ok {:done? true :responses []}))
        (r/ok {:done? true :responses [{:status ["done"]}]}))))
  (close! [_ {:keys [open?]}] (when open? (reset! open? false)) nil))

(defrecord FakeHost [w]
  ports/IHost
  (now [_] (:clock @w))
  (free-mb [_] (:free @w))
  (project-root [_ dir] (when (and dir (str/starts-with? dir "/")) dir))
  (project-deps [_ root] (get-in @w [:deps root] {:hash "h" :aliases #{"test"}}))
  (rss-mb [_ _] 77)
  (owner-status [_ owner] (if (contains? (:dead @w) owner) :dead :unknown))
  (publish-port! [_ dir port] (swap! w assoc-in [:files dir] port) true)
  (retract-port! [_ dir port]
    (swap! w (fn [s] (cond-> s (= port (get-in s [:files dir])) (update :files dissoc dir))))))

(defrecord FakeLedger [w]
  ports/ILedger
  (load-jvms [_] (:ledger @w))
  (save-jvms! [_ jvms] (swap! w assoc :ledger (vec jvms)) nil)
  (release! [_] nil))

(defn parts [w & [cfg]]
  (let [c (config/build {:repl/tick-ms 0} cfg)]
    {:config c :launcher (->FakeLauncher w) :wire (->FakeWire w) :host (->FakeHost w)
     :ledger (->FakeLedger w) :bus (telemetry/bus 100 [])}))

(defn service [w & [cfg]] (rt/service (parts w cfg)))

(defn advance! [w ms] (swap! w update :clock + ms))
