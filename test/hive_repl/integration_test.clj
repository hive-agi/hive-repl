(ns hive-repl.integration-test
  "Real nREPL JVMs on ephemeral ports, each 256 MB, stopped by the test that
   started them. No Emacs, no hive host."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [hive-addon.protocol :as proto]
            [hive-dsl.result :as r]
            [hive-repl.addon :as addon]
            [hive-repl.config :as config]
            [hive-repl.evals :as evals]
            [hive-repl.feed :as feed]
            [hive-repl.jvms :as jvms]
            [hive-repl.machine-test :refer [temp-dir]]
            [hive-repl.runtime :as rt]
            [hive-repl.sessions :as sessions]
            [hive-repl.supervisor :as supervisor]
            [hive-repl.telemetry :as telemetry]
            [hive-repl.trace :as trace]
            [hive-repl.trace.file :as file]))

(defn- alive? [pid]
  (boolean (some-> (java.lang.ProcessHandle/of pid) (.orElse nil) .isAlive)))

(defn- service [state & [cfg]]
  (rt/service (assoc (addon/machine-parts
                      (config/build {:repl/heap "256m" :repl/state-dir state :repl/min-free-mb 512} cfg))
                     :bus (telemetry/bus 100 []))))

(defn- project []
  (let [d (temp-dir)]
    (io/make-parents (io/file d "src/app/core.clj"))
    (spit (io/file d "src/app/core.clj") "(ns app.core)\n(defn answer [] 42)\n")
    (spit (io/file d "deps.edn")
          (pr-str {:paths ["src"]
                   :aliases {:test {:jvm-opts ["-Xmx3g"]
                                    :main-opts ["-e" "(System/exit 3)"]}}}))
    d))

(defn- value [svc req] (last (get-in (evals/eval! svc req) [:ok :values])))

(deftest ^:integration two-agents-one-warm-jvm
  (let [svc (service (temp-dir)) dir (project)]
    (try
      (let [[a b] (mapv deref (mapv #(future (sessions/spawn! svc {:dir dir :agent %})) ["a" "b"]))
            pid   (get-in a [:ok :jvm :pid])
            port  (get-in a [:ok :jvm :port])]
        (is (r/ok? a) (:message a))
        (is (= pid (get-in b [:ok :jvm :pid])))
        (is (= (str port) (slurp (io/file dir ".nrepl-port"))))
        (testing "namespaces and results are each agent's own, vars are shared"
          (is (= "42" (value svc {:dir dir :agent "a" :code "(require 'app.core) (in-ns 'app.core) (answer)"})))
          (is (= "\"app.core\"" (value svc {:dir dir :agent "a" :code "(str *ns*)"})))
          (is (= "\"user\"" (value svc {:dir dir :agent "b" :code "(str *ns*)"})))
          (is (= "nil" (value svc {:dir dir :code "*1"})) "a caller without a name sees no one's results")
          (is (= "42" (value svc {:dir dir :agent "b" :code "(app.core/answer)"}))))
        (testing "the heap cap beats the alias's own"
          (is (= (str (* 256 1024 1024)) (value svc {:dir dir :agent "b" :code "(.maxMemory (Runtime/getRuntime))"}))))
        (testing "a slow eval blocks only its session, and is interrupted alone"
          (let [slow (future (evals/eval! svc {:dir dir :agent "a" :code "(Thread/sleep 20000)"}))]
            (while (empty? (get-in (supervisor/snapshot svc) [:jvms 0 :running])) (Thread/sleep 20))
            (is (= "3" (value svc {:dir dir :agent "b" :code "(+ 1 2)"})))
            (is (= {:interrupted 1} (:ok (evals/interrupt! svc {:agent "a"}))))
            (is (false? (get-in (deref slow 10000 nil) [:ok :ok?])))
            (is (= "1" (value svc {:dir dir :agent "a" :code "1"})) "its session still works")))
        (testing "the feed shows both with vitals"
          (supervisor/tick! svc)
          (let [text (feed/text (feed/pool-doc (supervisor/snapshot svc) (telemetry/recent (:bus svc) 50)))]
            (is (every? #(str/includes? text %) ["a@" "b@" "/256 MB" "rss" "jvm-ready"]))))
        (testing "one agent leaves, the other works on"
          (is (= 1 (count (sessions/release-agent! svc "a" "gone"))))
          (is (= "42" (value svc {:dir dir :agent "b" :code "(app.core/answer)"})))
          (is (alive? pid)))
        (supervisor/shutdown! svc)
        (is (not (alive? pid)))
        (is (not (.exists (io/file dir ".nrepl-port")))))
      (finally (supervisor/shutdown! svc)))))

(deftest ^:integration a-running-eval-is-seen-in-the-trace-and-the-file
  (let [state (temp-dir) dir (project)
        a     (addon/->ReplAddon {:repl/heap "256m" :repl/state-dir state :repl/min-free-mb 512 :repl/cider :never}
                                 #(assoc (addon/machine-parts %) :bus (telemetry/bus 100 [])) (atom {}))]
    (is (:success? (proto/initialize! a {})))
    (try
      (let [svc    (:svc @(:state a))
            nm     (get-in (sessions/spawn! svc {:dir dir :agent "a"}) [:ok :session :name])
            path   (io/file (file/path-of (:transcripts svc) nm))
            latest #(peek (:entries (trace/select (:trace svc) {:session nm})))
            out    #(str/join (map :text (filter (comp #{:out} :kind) (:parts %))))
            heard  (promise)
            _      (trace/subscribe! (:trace svc) ::out #(when (= "first\n" (out (:entry %))) (deliver heard true)))
            slow   (future (evals/eval! svc {:session nm :code "(println \"first\") @(promise)"}))]
        (is (deref heard 20000 nil))
        (testing "output is there while the eval runs"
          (is (= ["first\n" nil] [(out (latest)) (:outcome (latest))]))
          (is (not (realized? slow)))
          (is (str/ends-with? (slurp path) "\nfirst\n")))
        (testing "an interrupt ends it"
          (evals/interrupt! svc {:session nm})
          (deref slow 10000 nil)
          (is (= :error (:outcome (latest)))))
        (testing "stderr, values, the namespace moved to, and an exception"
          (evals/eval! svc {:session nm :code "(require 'app.core) (in-ns 'app.core) (binding [*out* *err*] (println \"loud\")) :v"})
          (is (= #{:err :value} (set (map :kind (:parts (latest))))))
          (evals/eval! svc {:session nm :code "(throw (ex-info \"no\" {}))"})
          (is (= ["app.core" :error] ((juxt :ns :outcome) (latest))))
          (is (every? #(str/includes? (slurp path) %) ["loud\n" "=> :v\n" "app.core=> (throw" "! class clojure.lang.ExceptionInfo"])))
        (testing "a loud eval does not outgrow the trace"
          (evals/eval! svc {:session nm :code "(dotimes [_ 20000] (println \"0123456789\")) :end"})
          (is (= 60000 (:chars (latest))))
          (is (= ":end" (:text (peek (:parts (latest)))))))
        (proto/shutdown! a)
        (is (not (.exists path))))
      (finally (proto/shutdown! a)))))

(deftest ^:integration a-restart-leaves-no-orphan
  (let [state (temp-dir) dir (project)
        crashed (service state {:repl/on-shutdown :keep})
        {:keys [pid id]} (get-in (sessions/spawn! crashed {:dir dir :agent "a"}) [:ok :jvm])]
    (evals/eval! crashed {:dir dir :agent "a" :code "(def kept 7)"})
    (supervisor/shutdown! crashed)
    (is (alive? pid))
    (let [next-host (service state)]
      (try
        (is (= [id] (jvms/adopt! next-host)))
        (is (= "7" (value next-host {:dir dir :agent "a" :code "user/kept"})) "still warm")
        (testing "a broken socket is reopened"
          (.close ^java.net.Socket (get-in @(:conns next-host) [id :conn :socket]))
          (Thread/sleep 200)
          (is (= "7" (value next-host {:dir dir :agent "a" :code "user/kept"}))))
        (finally (supervisor/shutdown! next-host)))
      (is (not (alive? pid))))))

(deftest ^:integration a-jvm-whose-host-never-returns-ends-itself
  (let [svc (service (temp-dir) {:repl/idle-ms 1000}) dir (project)
        pid (get-in (sessions/spawn! svc {:dir dir :agent "a"}) [:ok :jvm :pid])]
    (try
      (is (= pid (parse-long (value svc {:dir dir :agent "a" :code "(.pid (java.lang.ProcessHandle/current))"}))))
      (evals/eval! svc {:dir dir :agent "a" :code "(System/setProperty \"hive.repl.host\" \"999999999\")"})
      (some-> (java.lang.ProcessHandle/of pid) (.orElse nil) .onExit
              (.get 15 java.util.concurrent.TimeUnit/SECONDS))
      (is (not (alive? pid)))
      (finally (supervisor/shutdown! svc)))))

(deftest ^:integration a-project-that-cannot-start-says-why
  (let [svc (service (temp-dir)) dir (temp-dir)]
    (spit (io/file dir "deps.edn") "{:deps {no.such/lib {:local/root \"missing\"}}}")
    (try
      (let [res (sessions/spawn! svc {:dir dir :agent "a"})]
        (is (= :repl/launch-failed (:error res)))
        (is (str/includes? (:message res) "no.such/lib"))
        (is (empty? (:jvms @(:pool svc)))))
      (finally (supervisor/shutdown! svc)))))
