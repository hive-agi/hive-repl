(ns hive-repl.surface-test
  "What the host and other addons see: verbs, CIDER seat, feed, lifecycle."
  (:require [clojure.data.json :as json]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing use-fixtures]]
            [hive-addon.protocol :as proto]
            [hive-addon.registry.commands :as commands]
            [hive-repl.addon :as addon]
            [hive-repl.fakes :as f]
            [hive-repl.feed :as feed]
            [hive-repl.machine-test :refer [temp-dir]]
            [hive-repl.supervisor :as supervisor]
            [hive-repl.telemetry :as telemetry]
            [hive-repl.trace.file :as file]
            [hive-repl.verbs :as verbs]
            [hive-spi.cider.ports :as cider]
            [hive-spi.cider.registry :as registry]
            [hive-spi.vessel :as vessel]
            [hive-vessel.renderer :as renderer]
            [hive-vessel.schema :as doc-schema]
            [malli.core :as m]))

(defn- clean [t]
  (registry/reset-registry!)
  (commands/clear!)
  (commands/clear-branches!)
  (try (t) (finally (registry/reset-registry!) (commands/clear!) (commands/clear-branches!))))

(use-fixtures :each clean)

(defn- mounted [w & [cfg extra]]
  (let [a (addon/->ReplAddon (or cfg {}) (fn [config] (merge (f/parts w config) extra)) (atom {}))]
    (assert (:success? (proto/initialize! a {:repl/tick-ms 0})))
    a))

(defn- code [command & {:as params}]
  (let [root (first (str/split command #" "))]
    ((get-in (commands/get-commands "code") [root :handler]) (assoc params :command command))))

(defn- editor
  "An editor's port that answers its own name; UP? is an atom."
  [up?]
  (let [res (fn [] {:content [{:type "text" :text (if @up? "[{\"name\":\"editor-1\"}]" "can't find socket")}]
                    :isError (not @up?)})]
    (reify cider/ICiderPort
      (cider-eval [_ _] (res)) (cider-doc [_ _] (res)) (cider-info [_ _] (res))
      (cider-complete [_ _] (res)) (cider-apropos [_ _] (res)) (cider-status [_ _] (res))
      (spawn-session [_ _] (res)) (connect-session [_ _] (res)) (list-sessions [_ _] (res))
      (kill-session [_ _] (res)) (kill-all-sessions [_ _] (res)) (ensure-connected [_ _] (res)))))

(defn- text [res] (get-in res [:content 0 :text]))

(deftest verbs-answer-mcp-text
  (mounted (f/world))
  (is (str/includes? (:text (code "repl spawn" :directory "/w" :agent_id "a")) "session a@w on new JVM"))
  (is (str/includes? (:text (code "repl eval" :session "a@w" :code "7")) "=> 7"))
  (is (:isError (code "repl eval" :session "a@w" :code "(boom)")))
  (is (= "a@w" (get-in (json/read-str (:text (code "repl sessions"))) [0 "name"])))
  (is (str/includes? (:text (code "repl vitals")) "heap 10/100 MB"))
  (is (str/includes? (:text (code "repl feed")) "session-opened"))
  (is (str/includes? (:text (code "repl close" :session "a@w" :agent_id "a")) "keeps running"))
  (is (:isError (code "repl nonsense")))
  (is (:isError (code "repl attach" :agent_id "a")))
  (is (every? #(str/includes? (:text (code "repl")) %) (keys verbs/verbs))))

(deftest params-are-read-leniently
  (is (= {:session "s" :dir "/w" :agent "me" :port 12 :exclusive? true :aliases ["dev" "test"]
          :extras ["-J-Da=b"]}
         (verbs/request {:session_name "s" :directory "/w" :_caller_id "me" :port "12" :exclusive "true"
                         :force false :aliases ":dev, :test" :jvm_opts ["-Da=b"]})))
  (testing "a list that arrives as JSON text"
    (is (= {:aliases ["dev" "test"] :extras ["-J-Da=b" "-J-Dc=d"]}
           (verbs/request {:aliases "[\"dev\", \":test\"]" :jvm_opts "[\"-Da=b\",\"-Dc=d\"]"})))
    (is (= ["[dev"] (:aliases (verbs/request {:aliases "[dev"}))) "broken JSON is taken as text"))
  (testing "the args an editor's spawn takes"
    (is (= ["-J-Da=b" "-J-Xmx1g" "-J-Xms1g" "-Srepro"]
           (:extras (verbs/request {:jvm_opts ["-Da=b"] :extra_args ["-J-Xmx1g" "-Xms1g" "-Srepro"]}))))))

(deftest coordinators-do-not-share-a-session
  (testing "the bare role yields to the caller id"
    (is (= "coordinator:1" (:agent (verbs/request {:agent_id "coordinator" :_caller_id "coordinator:1"}))))
    (is (= "ling-1" (:agent (verbs/request {:agent_id "ling-1" :_caller_id "coordinator:1"}))))
    (is (= "coordinator" (:agent (verbs/request {:agent_id "coordinator"})))))
  (mounted (f/world))
  (doseq [caller ["coordinator:1" "coordinator:2"]]
    (code "repl spawn" :directory "/w" :agent_id "coordinator" :_caller_id caller))
  (is (= #{"coordinator:1" "coordinator:2"}
         (set (map #(get % "agent-id") (json/read-str (:text (code "repl sessions"))))))))

(deftest with-no-editor-the-pool-is-the-cider-port
  (let [a (mounted (f/world)) port (registry/get-port)]
    (is (false? (:isError (cider/spawn-session port {:project_dir "/w" :agent_id "a"}))))
    (is (= {"name" "a@w" "status" "connected" "project-dir" "/w" "agent-id" "a"}
           (select-keys (first (json/read-str (text (cider/list-sessions port {}))))
                        ["name" "status" "project-dir" "agent-id"])))
    (is (str/includes? (text (cider/cider-eval port {:session_name "a@w" :code "1"})) "=> 1"))
    (is (:isError (cider/kill-session port {:session_name ""})))
    (is (:isError (cider/kill-session port {:session_name "a@w" :agent_id "b"})))
    (is (:isError (cider/kill-all-sessions port {})))
    (is (str/includes? (:text (code "cider eval" :session "a@w" :code "2")) "=> 2"))
    (proto/shutdown! a)
    (is (not (registry/port-set?)))
    (is (empty? (commands/get-commands "code")))))

(deftest the-cider-port-never-evaluates-in-another-agents-session
  (mounted (f/world))
  (let [port    (registry/get-port)
        rows    #(json/read-str (text (cider/list-sessions port {})))
        evals   #(into {} (map (juxt (fn [r] (get r "agent-id")) (fn [r] (get r "evals")))) (rows))]
    (cider/spawn-session port {:project_dir "/w" :agent_id "a"})
    (testing "a router that names a's session for b runs b in its own, on the same JVM"
      (is (str/includes? (text (cider/cider-eval port {:session_name "a@w" :code "1" :agent_id "b"})) "[b@w on "))
      (is (= {"a" 0 "b" 1} (evals)))
      (is (= 1 (count (set (map #(get % "jvm") (rows)))))))
    (testing "the owner, and a caller without an id, use the session they name"
      (cider/cider-eval port {:session_name "a@w" :code "1" :agent_id "a"})
      (cider/cider-eval port {:session_name "a@w" :code "1"})
      (is (= {"a" 2 "b" 1} (evals))))))

(deftest an-editor-that-answers-keeps-its-seat
  (let [up? (atom true) ed (editor up?) w (f/world)]
    (registry/set-port! ed)
    (commands/contribute! "code" "hive.emacs" {"cider" {:handler (fn [_] {:type "text" :text "from the editor"})}})
    (let [a (mounted w) port (registry/get-port)]
      (is (= "from the editor" (:text (code "cider eval" :code "1" :directory "/w"))))
      (is (str/includes? (text (cider/cider-eval port {:code "1" :directory "/w"})) "editor-1"))
      (testing "pool sessions stay reachable by name, and are listed beside the editor's"
        (code "repl spawn" :directory "/w" :agent_id "a")
        (is (str/includes? (:text (code "cider eval" :code "1" :session "a@w")) "=> 1"))
        (is (= ["editor-1" "a@w"] (map #(get % "name") (json/read-str (text (cider/list-sessions port {})))))))
      (testing "once it stops answering the pool serves"
        (reset! up? false)
        (f/advance! w 20000)
        (is (str/includes? (:text (code "cider eval" :code "1" :directory "/w" :agent_id "a")) "=> 1"))
        (is (str/includes? (text (cider/cider-eval port {:code "1" :directory "/w"})) "=> 1")))
      (proto/shutdown! a)
      (is (identical? ed (registry/get-port)))
      (is (= "from the editor" (:text (code "cider eval" :code "1")))))))

(deftest never-leaves-cider-alone
  (mounted (f/world) {:repl/cider :never})
  (is (not (registry/port-set?)))
  (is (= ["repl"] (keys (commands/get-commands "code")))))

(deftest a-bad-config-fails-the-mount-and-registers-nothing
  (let [a (addon/->ReplAddon {:repl/max-jvms 0} (fn [c] (f/parts (f/world) c)) (atom {}))]
    (is (false? (:success? (proto/initialize! a {}))))
    (is (= :down (:status (proto/health a))))
    (is (empty? (commands/get-commands "code")))))

(deftest feed-documents-are-valid
  (let [w (f/world) a (mounted w)
        hooks (proto/hooks a)]
    (is (m/validate doc-schema/Doc ((:repl/doc hooks))))
    (code "repl spawn" :directory "/w" :agent_id "a")
    (code "repl eval" :session "a@w" :code "1")
    (supervisor/tick! (:svc @(:state a)))
    (supervisor/tick! (:svc @(:state a)))
    (is (m/validate doc-schema/Doc ((:repl/doc hooks))))
    (let [doc (feed/agent-lens hooks {:agent/id "a"})]
      (is (m/validate doc-schema/Doc doc))
      (is (str/includes? (feed/text doc) "eval")))
    (is (nil? (feed/agent-lens hooks {:agent/id "other"})))
    (is (nil? (feed/agent-lens {} {:agent/id "a"})))))

(deftest the-panel-is-opt-in-and-reaches-every-vessel
  (let [ops (atom [])
        r (reify vessel/IRenderer
            (renderer-id [_] :test/renderer)
            (render! [_ xs] (swap! ops into xs) nil))]
    (renderer/register! r)
    (try
      (mounted (f/world))
      (code "repl spawn" :directory "/w" :agent_id "a")
      (is (empty? @ops))
      (code "repl feed open")
      (is (= [:ui/show-panel "repl"] ((juxt :op :panel/id) (last @ops))))
      (is (m/validate doc-schema/Doc (:doc (last @ops))))
      (code "repl feed close")
      (is (= {:op :ui/close-panel :panel/id "repl"} (last @ops)))
      (finally (renderer/unregister! r)))))

(deftest the-log-answers-text-and-data
  (mounted (f/world))
  (is (str/includes? (:text (code "repl log")) "(no evals)"))
  (doseq [a ["a" "b"]] (code "repl spawn" :directory "/w" :agent_id a))
  (code "repl eval" :session "a@w" :code "7")
  (code "repl eval" :session "b@w" :code "(boom)")
  (code "repl load-file" :session "a@w" :file "/w/x.clj")
  (let [text (:text (code "repl log"))]
    (is (every? #(str/includes? text %) ["a@w  on " "user=> 7\n=> 7\n;; ok, 0 ms" "Boom\n! class Boom\n;; error" "3 of 3 evals"])))
  (is (str/includes? (:text (code "repl log" :agent "b")) "1 of 1 evals"))
  (is (str/includes? (:text (code "repl log" :directory "/elsewhere")) "(no evals)"))
  (let [{:strs [cursor total entries]} (json/read-str (:text (code "repl log" :format "json" :failed "true")))]
    (is (= [1 "(boom)" "error" "err"] [total (get-in entries [0 "code"]) (get-in entries [0 "outcome"])
                                       (get-in entries [0 "parts" 0 "kind"])]))
    (is (str/includes? (:text (code "repl log" :since (str cursor))) "0 of 3 evals")))
  (testing "long text is cut unless asked for"
    (let [long-code (str/join (repeat 3000 "1")) _ (code "repl eval" :session "a@w" :code long-code)
          id        (get-in (json/read-str (:text (code "repl log" :limit 1 :format "json"))) ["entries" 0 "id"])]
      (is (str/includes? (:text (code "repl log" :limit 1)) (str "[1000 more characters: repl log id=" id "]")))
      (is (every? #(str/includes? (:text %) long-code) [(code "repl log" :id id) (code "repl log" :full true)])))))

(deftest the-log-is-live-in-every-vessel
  (let [ops   (atom [])
        all   "repl-log"
        one   "repl-log session=a@w"
        shown {all (promise) one (promise)}
        r (reify vessel/IRenderer
            (renderer-id [_] :test/renderer)
            (render! [_ xs]
              (swap! ops into xs)
              (doseq [{:panel/keys [id] :keys [doc]} xs
                      :when (str/includes? (pr-str doc) "=> :seen")]
                (deliver (shown id) doc))))]
    (mounted (f/world))
    (code "repl spawn" :directory "/w" :agent_id "a")
    (is (str/includes? (:text (code "repl log open")) "no vessel has registered"))
    (renderer/register! r)
    (try
      (is (str/includes? (:text (code "repl log open" :session "a@w")) (str (pr-str one) " is sent to test/renderer")))
      (code "repl eval" :session "a@w" :code ":seen")
      (doseq [id [all one]]
        (is (m/validate doc-schema/Doc (deref (shown id) 5000 nil)) id))
      (is (= (str "closed " (pr-str one)) (:text (code "repl log close" :session "a@w"))))
      (is (= [{:op :ui/close-panel :panel/id one}] (filter #(= :ui/close-panel (:op %)) @ops)))
      (is (= (str "closed " (pr-str all)) (:text (code "repl log close"))))
      (is (= "no such panel is open" (:text (code "repl log close"))))
      (finally (renderer/unregister! r)))))

(deftest transcripts-live-as-long-as-their-sessions
  (let [files (file/files (str (temp-dir) "/trace") 100000)
        path  (io/file (file/path-of files "a@w"))
        stale (io/file (file/path-of files "crashed@w"))]
    (io/make-parents stale)
    (spit stale "left by a crash")
    (let [a (mounted (f/world) {} {:transcripts files})]
      (is (not (.exists stale)))
      (is (str/includes? (:text (code "repl spawn" :directory "/w" :agent_id "a")) (str "tail -F '" path "'")))
      (is (= (str path) (get-in (json/read-str (:text (code "repl sessions"))) [0 "transcript"])))
      (code "repl eval" :session "a@w" :code ":first")
      (is (str/includes? (slurp path) "user=> :first\n=> :first\n"))
      (code "repl close" :session "a@w" :agent_id "a")
      (is (not (.exists path)))
      (is (str/includes? (:text (code "repl log")) ":first") "the trace itself outlives the session")
      (code "repl eval" :directory "/w" :agent_id "a" :code ":second")
      (is (.exists path))
      (proto/shutdown! a)
      (is (not (.exists path))))))

(deftest other-addons-read-and-follow-the-trace
  (let [a (mounted (f/world)) hooks (proto/hooks a) seen (atom [])]
    ((:repl/trace-subscribe! hooks) :t #(swap! seen conj (:event %)))
    (code "repl eval" :directory "/w" :agent_id "a" :code ":x")
    ((:repl/trace-unsubscribe! hooks) :t)
    (code "repl eval" :directory "/w" :agent_id "a" :code ":y")
    (is (= [:started :part :ended] @seen))
    (is (= [":x" ":y"] (map :code (:entries ((:repl/trace hooks) {:agent "a"})))))
    (is (m/validate doc-schema/Doc ((:repl/trace-doc hooks) {:agent "a"})))
    (is (str/includes? (feed/text (feed/agent-lens hooks {:agent/id "a"})) "user=> :y"))))

(deftest without-a-trace-the-log-says-so
  (mounted (f/world) {:repl/trace? false})
  (code "repl eval" :directory "/w" :agent_id "a" :code "1")
  (doseq [verb ["repl log" "repl log open"]]
    (is (:isError (code verb)) verb)))

(deftest a-timed-event-is-a-metric-of-the-repl-area
  (is (= [[:repl :eval] 12000000 :ok] (telemetry/metric {:type :eval :ms 12 :outcome :ok})))
  (is (= [[:repl :jvm-ready] 0 :ok] (telemetry/metric {:type :jvm-ready :ms 0})))
  (is (= [:error :error :error]
         (map #(peek (telemetry/metric {:type :eval :ms 1 :outcome %})) [:error :timeout :lost])))
  (is (nil? (telemetry/metric {:type :session-opened}))))

(deftest the-event-bus-is-bounded-and-isolates-listeners
  (let [seen (atom 0) bus (telemetry/bus 3 [(fn [_] (throw (ex-info "sink" {})))])]
    (telemetry/subscribe! bus :s (fn [_] (swap! seen inc)))
    (dotimes [n 5] (telemetry/emit! bus {:type :eval :at n}))
    (is (= [2 3 4] (map :at (telemetry/recent bus 10))))
    (is (= 5 @seen))
    (is (every? #(m/validate telemetry/Event %) (telemetry/recent bus 10)))))
