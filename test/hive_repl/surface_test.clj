(ns hive-repl.surface-test
  "What the host and other addons see: verbs, CIDER seat, feed, lifecycle."
  (:require [clojure.data.json :as json]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing use-fixtures]]
            [hive-addon.protocol :as proto]
            [hive-addon.registry.commands :as commands]
            [hive-repl.addon :as addon]
            [hive-repl.fakes :as f]
            [hive-repl.feed :as feed]
            [hive-repl.supervisor :as supervisor]
            [hive-repl.telemetry :as telemetry]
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

(defn- mounted [w & [cfg]]
  (let [a (addon/->ReplAddon (or cfg {}) (fn [config] (f/parts w config)) (atom {}))]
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
                         :force false :aliases ":dev, :test" :jvm_opts ["-Da=b"]}))))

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

(deftest the-event-bus-is-bounded-and-isolates-listeners
  (let [seen (atom 0) bus (telemetry/bus 3 [(fn [_] (throw (ex-info "sink" {})))])]
    (telemetry/subscribe! bus :s (fn [_] (swap! seen inc)))
    (dotimes [n 5] (telemetry/emit! bus {:type :eval :at n}))
    (is (= [2 3 4] (map :at (telemetry/recent bus 10))))
    (is (= 5 @seen))
    (is (every? #(m/validate telemetry/Event %) (telemetry/recent bus 10)))))
