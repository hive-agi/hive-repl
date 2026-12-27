(ns hive-repl.supervisor
  "Vitals, the pool's snapshot, and the loop that keeps the pool honest."
  (:require [hive-dsl.result :as r]
            [hive-repl.jvms :as jvms]
            [hive-repl.pool :as pool]
            [hive-repl.ports :as ports]
            [hive-repl.remote :as remote]
            [hive-repl.runtime :as rt]
            [hive-repl.sessions :as sessions]
            [hive-repl.telemetry :as telemetry]
            [taoensso.timbre :as log])
  (:import (java.util.concurrent Executors ScheduledExecutorService ThreadFactory TimeUnit)))

(def vitals-kept
  "Readings kept per JVM."
  60)

(defn sample!
  "Read JVM ID's vitals through its tooling session and keep them. Not counted
   as use of the JVM."
  [{:keys [host pool vitals] :as svc} id]
  (r/let-ok [link (rt/link-of svc id)
             v    (rt/tool-eval! svc link remote/vitals-code)]
    (if-not (map? v)
      (r/err :repl/no-vitals {:message (str "JVM " id " answered no vitals")})
      (let [v (assoc v
                     :at      (rt/now svc)
                     :rss-mb  (some->> (:pid (pool/jvm @pool id)) (ports/rss-mb host))
                     :cpu-pct (remote/cpu-pct (peek (get @vitals id)) v))]
        (swap! vitals update id #(vec (take-last vitals-kept (conj (or % []) v))))
        (r/ok v)))))

(defn- eval-stats [bus id]
  (let [xs (telemetry/recent bus Integer/MAX_VALUE #(and (= :eval (:type %)) (= id (:jvm %))))
        ms (vec (sort (keep :ms xs)))]
    {:evals  (count xs)
     :failed (count (remove #(= :ok (:outcome %)) xs))
     :p50-ms (when (seq ms) (nth ms (quot (count ms) 2)))
     :max-ms (peek ms)}))

(defn- stale-deps? [host {:keys [key dir]}]
  (boolean (and key (not= (:deps-hash key) (:hash (ports/project-deps host dir))))))

(defn snapshot
  "Plain data of the whole pool: every JVM with its sessions, load, latest
   vitals and eval statistics."
  [{:keys [pool vitals bus host] :as svc}]
  (let [p @pool t (rt/now svc)]
    {:at t
     :jvms (vec (for [{:keys [id] :as j} (sort-by :id (vals (:jvms p)))]
                  (-> (select-keys j [:id :dir :aliases :port :pid :status :owned? :heap :log])
                      (assoc :sessions    (mapv #(dissoc % :wire-id) (pool/sessions-of p id))
                             :running     (mapv #(select-keys % [:agent :session :started-at])
                                                (vals (:running j)))
                             :queued      (get @(:waiting svc) id 0)
                             :lease       (when (pool/lease-holder j t) (:lease j))
                             :idle-ms     (- t (:last-used-at j))
                             :stale-deps? (stale-deps? host j)
                             :vitals      (peek (get @vitals id))
                             :history     (vec (get @vitals id))
                             :stats       (eval-stats bus id)))))}))

(defn tick!
  "One pass: drop dead JVMs, release dead agents, stop idle JVMs, sample and
   publish the vitals of the rest."
  [{:keys [pool host bus] :as svc}]
  (doseq [id (keys (:jvms @pool))] (jvms/note-death! svc id))
  (doseq [agent (pool/agents @pool)
          :when (= :dead (ports/owner-status host agent))]
    (sessions/release-agent! svc agent "the agent ended"))
  (jvms/stop-idle! svc)
  (doseq [[id j] (:jvms @pool) :when (= :ready (:status j))]
    (r/let-ok [v (sample! svc id)]
      (telemetry/publish! bus {:type :vitals :at (:at v) :jvm id :dir (:dir j)
                               :vitals (assoc v :running (count (:running j))
                                              :queued (get @(:waiting svc) id 0))})))
  nil)

(defn every!
  "Call F every MS on one daemon thread named NM until `stop-loop!`. A pass that
   throws is logged and the next one still runs. Answers the executor."
  [nm ms f]
  (let [threads (reify ThreadFactory
                  (newThread [_ r] (doto (Thread. r (str nm)) (.setDaemon true))))
        ex      (Executors/newSingleThreadScheduledExecutor threads)
        pass    (fn [] (try (f) (catch Throwable t (log/warn t nm "pass failed"))))]
    (.scheduleWithFixedDelay ex ^Runnable pass (long ms) (long ms) TimeUnit/MILLISECONDS)
    ex))

(defn start-loop!
  "Tick SVC every :repl/tick-ms on one daemon thread and call AFTER with SVC
   after each pass. Answers the executor, or nil when the interval is 0."
  [{:keys [config] :as svc} after]
  (let [every (:repl/tick-ms config)]
    (when (pos? every)
      (every! "hive-repl-supervisor" every #(do (tick! svc) (after svc))))))

(defn stop-loop! [^ScheduledExecutorService ex]
  (when ex
    (.shutdownNow ex)
    (.awaitTermination ex 5 TimeUnit/SECONDS))
  nil)

(defn shutdown!
  "Refuse new work, then stop our JVMs (:repl/on-shutdown :stop) or leave them
   for the next host to adopt (:keep). Attached JVMs are only let go."
  [{:keys [pool closed? config ledger launches] :as svc}]
  (reset! closed? true)
  (doseq [p (vals @launches)] (deref p (:repl/launch-timeout-ms config) nil))
  (if (= :keep (:repl/on-shutdown config))
    (doseq [id (keys (:jvms @pool))] (rt/disconnect! svc id))
    (run! deref (mapv #(future (jvms/stop-jvm! svc % "shutdown")) (vals (:jvms @pool)))))
  (ports/release! ledger)
  nil)
