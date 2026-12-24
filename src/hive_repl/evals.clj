(ns hive-repl.evals
  "Running code in a pooled JVM: which session, whose turn, what came back."
  (:require [clojure.string :as str]
            [hive-dsl.result :as r]
            [hive-repl.jvms :as jvms]
            [hive-repl.pool :as pool]
            [hive-repl.ports :as ports]
            [hive-repl.remote :as remote]
            [hive-repl.runtime :as rt]
            [hive-repl.sessions :as sessions]
            [hive-repl.trace :as trace]))

(def turn-poll-ms 25)

;; -----------------------------------------------------------------------------
;; Turns
;; -----------------------------------------------------------------------------

(defn- await-until!
  "Poll F until it answers non-nil or DEADLINE. The answer or nil."
  [svc deadline f]
  (loop []
    (or (f)
        (when (< (rt/now svc) deadline)
          (Thread/sleep (long turn-poll-ms))
          (recur)))))

(defn- gone [id] (r/err :repl/unknown-jvm {:message (str "JVM " id " is gone")}))

(defn- await-turn!
  "Register eval E on JVM ID once neither another agent's lease nor an eval of
   the same session is in the way."
  [svc id e deadline]
  (let [last-answer (volatile! nil)]
    (or (await-until! svc deadline
                      (fn []
                        (let [a (rt/decide! svc #(pool/begin-eval % id e (rt/now svc)))]
                          (vreset! last-answer a)
                          (cond (:ok? a) (r/ok e) (:gone? a) (gone id)))))
        (if-let [holder (:blocked-by @last-answer)]
          (r/err :repl/leased {:message (str "timed out waiting: " holder " holds the lease on " id)})
          (r/err :repl/busy {:message (str "timed out waiting: session " (:session e)
                                           " still runs an earlier eval; `repl interrupt` ends it")})))))

(defn- take-exclusive!
  "Lease JVM ID to AGENT up to DEADLINE and wait until nobody else's eval runs.
   ok true when the lease is new and the caller must release it."
  [{:keys [pool] :as svc} id agent deadline]
  (let [got (await-until! svc deadline
                          (fn []
                            (let [t (rt/now svc)
                                  a (rt/decide! svc #(pool/take-lease % id agent t (max 1 (- deadline t))))]
                              (when (or (:ok? a) (:gone? a)) a))))
        others #(pool/others-running @pool id agent)]
    (cond
      (nil? got)   (r/err :repl/leased {:message (str "timed out waiting for the lease on " id)})
      (:gone? got) (gone id)
      (await-until! svc deadline #(when (empty? (others)) true)) (r/ok (not (:renewed? got)))
      :else
      (let [waiting-for (str/join ", " (others))]
        (when-not (:renewed? got) (rt/decide! svc #(pool/release-lease % id agent)))
        (r/err :repl/busy {:message (str "timed out waiting for " waiting-for " to finish on " id)})))))

;; -----------------------------------------------------------------------------
;; Targets
;; -----------------------------------------------------------------------------

(defn- temporary-session! [svc j]
  (r/let-ok [link    (rt/link-of svc (:id j))
             wire-id (rt/clone! svc (:conn link))]
    (r/ok {:jvm j :temporary? true
           :session {:jvm (:id j) :wire-id wire-id
                     :agent (str "anonymous-" (subs (str (random-uuid)) 0 8))}})))

(defn- target!
  "The JVM and session a request runs in: a named session, else a port, else
   the caller's session on the warm JVM of :dir. Without an agent the session
   is temporary, so nothing it binds is seen by the next caller."
  [{:keys [pool] :as svc} {:keys [session agent port dir] :as req}]
  (if session
    (if-let [s (pool/session @pool session)]
      (r/ok {:jvm (pool/jvm @pool (:jvm s)) :session s})
      (r/err :repl/unknown-session
             {:message (str "unknown session " (pr-str session) "; no other is used instead. Known: "
                            (or (not-empty (str/join ", " (sort (keys (:sessions @pool))))) "(none)"))}))
    (r/let-ok [j (cond
                   port  (jvms/attach! svc req)
                   dir   (jvms/acquire! svc req)
                   :else (r/err :repl/no-target {:message "name a session, a port or a directory"}))]
      (if agent
        (r/let-ok [s (sessions/open! svc j agent nil)] (r/ok {:jvm j :session s}))
        (temporary-session! svc j)))))

;; -----------------------------------------------------------------------------
;; Running
;; -----------------------------------------------------------------------------

(defn- queued
  "Call F while JVM ID counts one more waiting eval."
  [{:keys [waiting]} id f]
  (swap! waiting update id (fnil inc 0))
  (try (f)
       (finally (swap! waiting (fn [m] (let [n (dec (get m id 1))]
                                         (if (pos? n) (assoc m id n) (dissoc m id))))))))

(defn- run-op!
  "Send MSG in the target's session as a counted eval. ON-TURN is called when
   nothing is in its way any more, ON-MESSAGE with each response. ok
   {:responses ..}."
  [{:keys [wire config pool] :as svc} {:keys [jvm session]} msg
   {:keys [timeout-ms exclusive? agent eval-id on-turn on-message]}]
  (let [id       (:id jvm)
        agent    (or agent (:agent session))
        eval-id  (or eval-id (str (random-uuid)))
        deadline (+ (rt/now svc) (or timeout-ms (:repl/eval-timeout-ms config)))
        entry    {:id eval-id :agent agent :session (:name session)
                  :wire-id (:wire-id session) :started-at (rt/now svc)}]
    (r/let-ok [link   (rt/link-of svc id)
               fresh? (if exclusive?
                        (queued svc id #(take-exclusive! svc id agent deadline))
                        (r/ok false))]
      (try
        (r/let-ok [_ (queued svc id #(await-turn! svc id entry deadline))]
          (try
            (when on-turn (on-turn))
            (ports/request! wire (:conn link) (assoc msg :id eval-id :session (:wire-id session))
                            {:timeout-ms (max 1 (- deadline (rt/now svc))) :interrupt? true
                             :on-message on-message})
            (finally (swap! pool pool/end-eval id eval-id (rt/now svc)))))
        (finally (when fresh? (rt/decide! svc #(pool/release-lease % id agent))))))))

(defn- timeout-error [ms answer]
  (r/err :repl/eval-timeout
         {:message (str "no answer in " ms " ms; the eval was interrupted"
                        (when-let [out (not-empty (str/trim (:out answer)))]
                          (str "\noutput so far:\n" out)))}))

(defn- tracer
  "How the trace follows eval ID of REQ on the target: :begin! when its turn
   comes, :message! with each response, :end! with how it ended. One that never
   got its turn begins when it ends."
  [{:keys [trace] :as svc} id {:keys [jvm session]} {:keys [code ns kind agent parent]}]
  (let [begun (delay (trace/begin! trace (cond-> {:id id :kind (or kind :eval) :code code :ns ns :at (rt/now svc)
                                                  :agent (or agent (:agent session)) :session (:name session)
                                                  :jvm (:id jvm) :dir (:dir jvm)}
                                           parent (assoc :parent parent))))]
    {:begin!   (fn [] @begun)
     :message! (fn [msg] (run! #(trace/part! trace id %) (remote/parts msg)))
     :end!     (fn [how] @begun (trace/end! trace id (assoc how :at (rt/now svc))))}))

(defn eval!
  "Evaluate REQ's :code. REQ also names the target (:session, :port or :dir),
   :agent, :ns, :timeout-ms, :exclusive? (alone in the JVM: reloads, test
   runs), the :kind the trace files it under and the :parent span it was run
   for. ok {:ok? :out :err :values
   :ns :ex :session :jvm :ms}."
  [{:keys [config] :as svc} {:keys [code ns] :as req}]
  (if (str/blank? code)
    (r/err :repl/no-code {:message "eval needs code"})
    (r/let-ok [{:keys [jvm session temporary?] :as target} (target! svc req)]
      (let [started (rt/now svc)
            id      (str (random-uuid))
            {:keys [begin! message! end!]} (tracer svc id target req)
            res     (try (run-op! svc target (cond-> {:op "eval" :code code} ns (assoc :ns ns))
                                  (assoc req :eval-id id :on-turn begin! :on-message message!))
                         (catch Throwable t
                           (end! {:outcome :lost :reason (str t)})
                           (throw t)))
            ms      (- (rt/now svc) started)
            failed? (r/err? res)
            {:keys [responses timed-out?]} (:ok res)
            answer  (when-not failed? (remote/answer responses (:repl/output-max config)))
            outcome (cond failed? :lost timed-out? :timeout (:ok? answer) :ok :else :error)]
        (end! {:outcome outcome :ns (:ns answer) :reason (if failed? (:message res) (:ex answer))})
        (when temporary? (sessions/close-wire-session! svc session))
        (rt/emit! svc :eval
                  (cond-> {:jvm (:id jvm) :dir (:dir jvm) :session (:name session) :ms ms
                           :agent   (or (:agent req) (:agent session))
                           :outcome outcome
                           :reason  (if failed? (name (:error res)) (:ex answer))}
                    (:trace svc)              (assoc :trace id)
                    (:repl/feed-code? config) (assoc :code code)))
        (when failed? (jvms/note-death! svc (:id jvm)))
        (cond
          failed?    res
          timed-out? (timeout-error ms answer)
          :else      (r/ok (assoc answer :session (:name session) :jvm (:id jvm) :ms ms)))))))

(defn op!
  "Send the read-only nREPL op MSG (completions, lookup) in the target REQ
   names. ok the merged response."
  [svc req msg]
  (r/let-ok [{:keys [session temporary?] :as target} (target! svc req)]
    (let [res (run-op! svc target msg (assoc req :timeout-ms rt/tooling-timeout-ms))]
      (when temporary? (sessions/close-wire-session! svc session))
      (r/let-ok [{:keys [responses]} res] (r/ok (apply merge responses))))))

(defn interrupt!
  "Interrupt what runs in :session, or without one everything :agent runs."
  [{:keys [pool wire] :as svc} {:keys [session agent]}]
  (let [hits (for [j (vals (:jvms @pool))
                   e (vals (:running j))
                   :when (if session (= session (:session e)) (= agent (:agent e)))]
               [(:id j) e])]
    (doseq [[id e] hits]
      (r/let-ok [link (rt/link-of svc id)]
        (ports/request! wire (:conn link)
                        {:op "interrupt" :session (:wire-id e) :interrupt-id (:id e)}
                        {:timeout-ms rt/tooling-timeout-ms})))
    (r/ok {:interrupted (count hits)})))
