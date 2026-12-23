(ns hive-repl.service-test
  "The multiplexer over in-memory ports."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [hive-dsl.result :as r]
            [hive-repl.evals :as evals]
            [hive-repl.fakes :as f]
            [hive-repl.jvms :as jvms]
            [hive-repl.sessions :as sessions]
            [hive-repl.supervisor :as supervisor]
            [hive-repl.telemetry :as telemetry]))

(defn- until [f]
  (loop [n 200] (cond (f) true (zero? n) false :else (do (Thread/sleep 5) (recur (dec n))))))

(deftest agents-of-one-worktree-share-one-jvm
  (let [w (f/world {:launch-ms 50}) svc (f/service w)
        res (mapv deref (mapv #(future (sessions/spawn! svc {:dir "/w" :agent %})) ["a" "b" "c"]))]
    (is (every? r/ok? res))
    (is (= 1 (count (f/logged w :launch))) "concurrent spawns share one start")
    (is (= 1 (count (set (map #(get-in % [:ok :jvm :id]) res)))))
    (is (= 3 (count (set (map #(get-in % [:ok :session :wire-id]) res)))))
    (is (= [false true true] (sort (map #(get-in % [:ok :reused?]) res))))))

(deftest worktrees-never-share
  (let [w (f/world) svc (f/service w)]
    (sessions/spawn! svc {:dir "/w1" :agent "a"})
    (sessions/spawn! svc {:dir "/w2" :agent "a"})
    (is (= 2 (count (f/logged w :launch))))))

(deftest a-failed-start-is-reported-to-everyone-and-forgotten
  (let [w (f/world {:launch-ms 30 :launch-error (r/err :repl/launch-failed {:message "no deps"})})
        svc (f/service w)
        res (mapv deref (mapv #(future (sessions/spawn! svc {:dir "/w" :agent %})) ["a" "b"]))]
    (is (= #{:repl/launch-failed} (set (map :error res))))
    (is (empty? (:jvms @(:pool svc))))
    (is (empty? @(:launches svc)))))

(deftest a-jvm-that-answers-from-another-directory-is-refused
  (let [w (f/world {:answers-from "/elsewhere"}) svc (f/service w)
        res (sessions/spawn! svc {:dir "/w" :agent "a"})]
    (is (= :repl/wrong-process (:error res)))
    (is (= 1 (count (f/logged w :stop))))
    (is (empty? (:jvms @(:pool svc))))))

(deftest low-memory-refuses-a-start
  (let [w (f/world {:free 100}) svc (f/service w)]
    (is (= :repl/low-memory (:error (sessions/spawn! svc {:dir "/w" :agent "a"}))))
    (is (empty? (f/logged w :launch)))))

(deftest the-operators-port-is-never-touched
  (let [w (f/world) svc (f/service w)]
    (f/listen! w 7910 "/w")
    (doseq [res [(sessions/connect! svc {:port 7910 :agent "a"})
                 (evals/eval! svc {:port 7910 :agent "a" :code "1"})]]
      (is (= :repl/forbidden-port (:error res))))
    (is (empty? (f/logged w :open)))
    (testing "and no config lifts it"
      (is (= :repl/forbidden-port
             (:error (sessions/connect! (f/service w {:repl/forbidden-ports #{1}}) {:port 7910 :agent "a"})))))))

(deftest attaching
  (let [w (f/world) svc (f/service w)]
    (f/listen! w 5555 "/w")
    (testing "a server of another project is refused"
      (is (= :repl/wrong-project (:error (sessions/connect! svc {:port 5555 :dir "/other" :agent "a"}))))
      (is (empty? (:jvms @(:pool svc)))))
    (testing "an attached JVM is let go, never stopped"
      (let [{:keys [jvm]} (:ok (sessions/connect! svc {:port 5555 :dir "/w" :agent "a"}))]
        (is (false? (:owned? jvm)))
        (is (= {:stopped? false :standing :foreign :jvm (:id jvm)}
               (:ok (sessions/stop! svc {:id (:id jvm) :agent "a"}))))
        (is (get-in @w [:procs 5555 :alive?]))
        (is (empty? (f/logged w :stop)))))))

(deftest evals-run-where-they-are-named
  (let [w (f/world) svc (f/service w)
        s (get-in (sessions/spawn! svc {:dir "/w" :agent "a"}) [:ok :session])]
    (is (= ["42"] (get-in (evals/eval! svc {:session (:name s) :code "42"}) [:ok :values])))
    (is (= [:eval (:wire-id s) "42"] (last (f/logged w :eval))))
    (is (= :repl/unknown-session (:error (evals/eval! svc {:session "nope" :dir "/w" :code "1"}))))
    (is (= :repl/no-target (:error (evals/eval! svc {:code "1"}))))
    (is (= :repl/no-code (:error (evals/eval! svc {:session (:name s) :code " "}))))
    (is (false? (get-in (evals/eval! svc {:session (:name s) :code "(boom)"}) [:ok :ok?])))
    (testing "without an agent the session is closed again"
      (let [before (count (f/logged w :close))]
        (is (r/ok? (evals/eval! svc {:dir "/w" :code "1"})))
        (is (= (inc before) (count (f/logged w :close))))
        (is (= 1 (count (:sessions @(:pool svc)))))))))

(deftest an-exclusive-eval-waits-and-keeps-others-out
  (let [gate (promise) w (f/world {:gates {"block" gate}}) svc (f/service w)
        id (get-in (sessions/spawn! svc {:dir "/w" :agent "a"}) [:ok :jvm :id])
        _ (sessions/spawn! svc {:dir "/w" :agent "b"})
        running #(count (get-in @(:pool svc) [:jvms id :running]))
        slow (future (evals/eval! svc {:dir "/w" :agent "a" :code "block"}))]
    (is (until #(= 1 (running))))
    (let [alone (future (evals/eval! svc {:dir "/w" :agent "b" :code "reload" :exclusive? true}))]
      (is (until #(= "b" (get-in @(:pool svc) [:jvms id :lease :owner]))))
      (is (not (realized? alone)) "waits for a's eval")
      (is (= 1 (get-in (supervisor/snapshot svc) [:jvms 0 :queued])))
      (deliver gate true)
      (is (r/ok? @slow))
      (is (r/ok? @alone))
      (is (= ["block" "reload"] (map last (take-last 2 (f/logged w :eval)))))
      (is (nil? (get-in @(:pool svc) [:jvms id :lease])) "the lease ends with the eval"))))

(deftest a-leased-jvm-names-its-holder
  (let [w (f/world) svc (f/service w)]
    (sessions/spawn! svc {:dir "/w" :agent "a"})
    (sessions/spawn! svc {:dir "/w" :agent "b"})
    (is (r/ok? (sessions/lease! svc {:dir "/w" :agent "a"})))
    (let [late (future (evals/eval! svc {:dir "/w" :agent "b" :code "1" :timeout-ms 10}))]
      (Thread/sleep 50)
      (f/advance! w 100)
      (is (= :repl/leased (:error @late)))
      (is (str/includes? (:message @late) "a holds the lease")))
    (is (= :repl/leased (:error (sessions/lease! svc {:dir "/w" :agent "b"}))))))

(deftest stopping-needs-consent-of-the-others
  (let [w (f/world) svc (f/service w)
        id (get-in (sessions/spawn! svc {:dir "/w" :agent "a"}) [:ok :jvm :id])]
    (sessions/spawn! svc {:dir "/w" :agent "b"})
    (is (= :repl/in-use (:error (sessions/stop! svc {:id id :agent "a"}))))
    (is (= :repl/not-yours (:error (sessions/close! svc {:session "b@w" :agent "a"}))))
    (is (get-in (sessions/stop! svc {:id id :agent "a" :force? true}) [:ok :stopped?]))
    (is (empty? (:files @w)) "the port file goes with the JVM")))

(deftest a-dead-agent-loses-only-its-own-sessions
  (let [w (f/world) svc (f/service w)]
    (sessions/spawn! svc {:dir "/w" :agent "a"})
    (sessions/spawn! svc {:dir "/w" :agent "b"})
    (swap! w assoc :dead #{"a"})
    (supervisor/tick! svc)
    (is (= ["b@w"] (keys (:sessions @(:pool svc)))))
    (is (r/ok? (evals/eval! svc {:session "b@w" :code "1"})))
    (is (empty? (f/logged w :stop)))))

(deftest only-idle-jvms-are-stopped
  (let [w (f/world) svc (f/service w {:repl/idle-ms 1000})]
    (sessions/spawn! svc {:dir "/old" :agent "a"})
    (f/advance! w 900)
    (sessions/spawn! svc {:dir "/new" :agent "a"})
    (f/advance! w 200)
    (supervisor/tick! svc)
    (is (= ["/new"] (map :dir (vals (:jvms @(:pool svc))))))
    (testing "vitals sampling is no use of a JVM"
      (f/advance! w 900)
      (supervisor/tick! svc)
      (is (empty? (:jvms @(:pool svc)))))))

(deftest a-dead-jvm-is-replaced
  (let [w (f/world) svc (f/service w)
        port (get-in (sessions/spawn! svc {:dir "/w" :agent "a"}) [:ok :jvm :port])]
    (f/kill! w port)
    (let [res (sessions/spawn! svc {:dir "/w" :agent "a"})]
      (is (r/ok? res))
      (is (not= port (get-in res [:ok :jvm :port])))
      (is (= 1 (count (:jvms @(:pool svc))))))
    (is (some #(= :jvm-died (:type %)) (telemetry/recent (:bus svc) 50)))))

(deftest a-restarted-host-adopts-what-is-proven-its-own
  (let [w (f/world) before (f/service w {:repl/on-shutdown :keep})
        {:keys [id port]} (get-in (sessions/spawn! before {:dir "/w" :agent "a"}) [:ok :jvm])]
    (supervisor/shutdown! before)
    (is (= :repl/closed (:error (sessions/spawn! before {:dir "/w" :agent "a"}))))
    (f/listen! w 6000 "/w")
    (swap! w update :ledger conj {:id "stranger" :dir "/w" :port 6000 :pid 1 :owned? true})
    (let [after (f/service w)]
      (is (= [id] (jvms/adopt! after)))
      (is (get-in @w [:procs 6000 :alive?]) "an unproven process is left alone")
      (is (get-in (sessions/spawn! after {:dir "/w" :agent "b"}) [:ok :reused?]))
      (supervisor/shutdown! after)
      (is (not (get-in @w [:procs port :alive?])) "the default shutdown leaves no orphan"))))

(deftest telemetry-carries-no-code-unless-asked
  (let [w (f/world)
        codes (fn [cfg]
                (let [svc (f/service w cfg)]
                  (evals/eval! svc {:dir "/w" :agent "a" :code "(secret)"})
                  (keep :code (telemetry/recent (:bus svc) 50))))]
    (is (empty? (codes {})))
    (is (= ["(secret)"] (codes {:repl/feed-code? true})))))

(deftest a-snapshot-shows-load-and-vitals
  (let [w (f/world) svc (f/service w)]
    (sessions/spawn! svc {:dir "/w" :agent "a"})
    (evals/eval! svc {:dir "/w" :agent "a" :code "1"})
    (let [seen (atom [])]
      (telemetry/subscribe! (:bus svc) :t #(swap! seen conj %))
      (supervisor/tick! svc)
      (is (= [[:vitals 10 0]] (map (juxt :type (comp :heap-used-mb :vitals) (comp :queued :vitals)) @seen)))
      (is (not-any? #(= :vitals (:type %)) (telemetry/recent (:bus svc) 50)) "readings do not crowd the ring"))
    (let [[j] (:jvms (supervisor/snapshot svc))]
      (is (= {:heap-used-mb 10 :rss-mb 77} (select-keys (:vitals j) [:heap-used-mb :rss-mb])))
      (is (= 1 (get-in j [:stats :evals])))
      (is (false? (:stale-deps? j)))
      (is (= [nil] (map :wire-id (:sessions j)))))
    (swap! w assoc-in [:deps "/w"] {:hash "changed" :aliases #{"test"}})
    (is (:stale-deps? (first (:jvms (supervisor/snapshot svc)))))))
