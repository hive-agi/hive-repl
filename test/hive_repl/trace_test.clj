(ns hive-repl.trace-test
  "The eval trace: its fold, its limits, its projections and its files."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [hive-repl.evals :as evals]
            [hive-repl.fakes :as f]
            [hive-repl.machine-test :refer [temp-dir]]
            [hive-repl.mask :as mask]
            [hive-repl.sessions :as sessions]
            [hive-repl.trace :as trace]
            [hive-repl.trace.file :as file]
            [hive-repl.trace.view :as view]
            [hive-vessel.schema :as doc-schema]
            [malli.core :as m])
  (:import (java.nio.file Files LinkOption)
           (java.nio.file.attribute PosixFilePermissions)))

(def limits {:max-entries 100 :max-chars 100000 :entry-chars 1000})

(defn- told!
  "Tell STORE one whole eval of SESSION with PARTS."
  [store id session code & parts]
  (trace/begin! store {:id id :code code :at 10 :agent (str "agent-of-" session) :session session :jvm "j" :dir "/w"})
  (doseq [[kind text] parts] (trace/part! store id {:kind kind :text text}))
  (trace/end! store id {:at 15 :outcome (if (some #{:ex} (map first parts)) :error :ok) :ns "user"}))

(defn- ids [page] (mapv :id (:entries page)))

(deftest an-eval-is-told-as-it-happens
  (let [store (trace/store limits) seen (atom [])]
    (trace/subscribe! store :t #(swap! seen conj %))
    (told! store "1" "a@w" "(f)" [:out "he"] [:out "llo\n"] [:err "warn"] [:value "7"])
    (is (= [:started :part :part :part :part :ended] (map :event @seen)))
    (is (every? #(m/validate trace/Event %) @seen))
    (is (= [true false true false] (keep :fresh? @seen)))
    (let [entry (first (:entries (trace/select store {})))]
      (is (= [{:kind :out :text "hello\n"} {:kind :err :text "warn"} {:kind :value :text "7"}] (:parts entry)))
      (is (= [:ok 5 "user" 0] ((juxt :outcome :ms :ns :cut) entry)))
      (testing "what subscribers write down is what a reader of the entry sees"
        (is (= (str/join (map view/event-text @seen)) (view/entry-text entry)))
        (is (str/includes? (view/entry-text entry) "user=> (f)\nhello\nwarn\n=> 7\n;; ok, 5 ms"))))))

(deftest the-prompt-names-the-session-s-namespace
  (let [store (trace/store limits) nss #(mapv :ns (:entries (trace/select store {})))]
    (trace/begin! store {:id "1" :code "(in-ns 'app)" :at 1 :session "a"})
    (trace/end! store "1" {:at 2 :outcome :ok :ns "app"})
    (trace/begin! store {:id "2" :code "1" :at 3 :session "a"})
    (trace/begin! store {:id "3" :code "1" :at 3 :session "b"})
    (trace/begin! store {:id "4" :code "1" :at 3 :session "a" :ns "other"})
    (is (= ["user" "app" "user" "other"] (nss)))
    (trace/retain-sessions! store (constantly ["b"]))
    (trace/begin! store {:id "5" :code "1" :at 4 :session "a"})
    (is (= "user" (peek (nss))))))

(deftest the-trace-is-bounded
  (testing "by the number of evals; a running one is never dropped"
    (let [store (trace/store (assoc limits :max-entries 3))]
      (trace/begin! store {:id "running" :code "(loop)" :at 0 :session "r"})
      (dotimes [n 5] (told! store (str n) "a" "1"))
      (is (= ["running" "3" "4"] (ids (trace/select store {}))))))
  (testing "by the text of one eval; its value is still shown"
    (let [store (trace/store (assoc limits :entry-chars 10))]
      (told! store "1" "a" "(f)" [:out "12345678"] [:out "90abc"] [:out "more"] [:value "7"])
      (let [{:keys [parts cut chars]} (first (:entries (trace/select store {})))]
        (is (= [{:kind :out :text "1234567890"} {:kind :value :text "7"}] parts))
        (is (= [7 10] [cut chars])))))
  (testing "by all text together, and what is dropped is no longer counted"
    (let [store (trace/store (assoc limits :max-chars 25))]
      (dotimes [n 9] (told! store (str n) "a" "code" [:out "123456"]))
      (is (= ["7" "8"] (ids (trace/select store {}))))
      (is (= 20 (:chars @(:state store)))))))

(deftest a-swarm-can-query-and-follow-it
  (let [store (trace/store limits)]
    (told! store "1" "a" "(+ 1 2)" [:value "3"])
    (told! store "2" "b" "(boom)" [:err "Boom"] [:ex "class Boom"])
    (told! store "3" "a" "(print :Needle)" [:out ":Needle"])
    (is (= ["1" "3"] (ids (trace/select store {:session "a"}))))
    (is (= ["2"] (ids (trace/select store {:agent "agent-of-b"}))))
    (is (= ["2"] (ids (trace/select store {:failed? true}))))
    (is (= ["3"] (ids (trace/select store {:text "needle"}))))
    (is (= ["2"] (ids (trace/select store {:id "2"}))))
    (is (= ["2" "3"] (ids (trace/select store {:limit 2}))))
    (testing "a cursor walks every change once, and a running eval comes back when it changed"
      (let [page1 (trace/select store {:since 0 :limit 2}) page2 (trace/select store {:since (:cursor page1)})]
        (is (= [["1" "2"] ["3"]] [(ids page1) (ids page2)]))
        (is (empty? (ids (trace/select store {:since (:cursor page2)}))))
        (trace/begin! store {:id "4" :code "(slow)" :at 20 :session "a"})
        (let [page3 (trace/select store {:since (:cursor page2)})]
          (is (= ["4"] (ids page3)))
          (is (empty? (ids (trace/select store {:since (:cursor page3)}))))
          (trace/part! store "4" {:kind :out :text "x"})
          (is (= ["4"] (ids (trace/select store {:since (:cursor page3)})))))))
    (testing "a store that is off takes everything and answers nothing"
      (told! nil "1" "a" "1")
      (is (= {:cursor 0 :total 0 :entries []} (trace/select nil {}))))))

(deftest what-looks-like-a-secret-is-hidden
  (doseq [[s hidden] {"(login \"sk-abcdefghijklmnop1234\")"            "abcdefghijklmnop1234"
                      "ghp_abcdefghijklmnopqrst12"                     "abcdefghijkl"
                      "Authorization: Bearer abcdefghijklmnop.qrst"    "abcdefghijklmnop"
                      "{:db/password \"hun\\\"ter2\" :user \"me\"}"  "ter2"
                      "{:api-key   \"plain\"}"                         "plain"
                      "-----BEGIN RSA PRIVATE KEY-----\nMIIEabc\n-----END RSA PRIVATE KEY-----" "MIIEabc"}]
    (is (not (str/includes? (mask/mask s) hidden)) s)
    (is (str/includes? (mask/mask s) mask/redacted) s))
  (is (= "{:db/password \"<redacted>\" :user \"me\"}" (mask/mask "{:db/password \"hunter2\" :user \"me\"}")))
  (doseq [s ["" "(+ 1 2)" "task-1798000000000000000000" "sk-short" "{:password pw}" "-----BEGIN CERTIFICATE-----\nMIIE" "-----BEGIN "
             "{:tokens 12 :a \"b\"}" ":" "a::b \"c\""]]
    (is (= s (mask/mask s)))))

(deftest entries-project-to-valid-documents
  (let [store (trace/store limits)]
    (is (m/validate doc-schema/Doc (view/log-doc "log" [])))
    (told! store "1" "a" "(f)" [:out (str/join "\n" (range 100))] [:err "w"] [:value "7"] [:ex "class E"])
    (trace/begin! store {:id "2" :code "(slow)" :at 20 :session "a"})
    (let [entries (:entries (trace/select store {})) doc (view/log-doc "log" entries)]
      (is (m/validate doc-schema/Doc doc))
      (is (str/includes? (pr-str doc) "60 lines above"))
      (is (str/includes? (view/text entries) ";; running"))
      (is (m/validate trace/Entry (trace/brief (first entries) 10)))
      (is (str/includes? (view/text [(trace/brief (first entries) 10)]) "more characters: repl log id=1]")))))

;; -----------------------------------------------------------------------------
;; Through the pool
;; -----------------------------------------------------------------------------

(defn- entry-of [svc query] (first (:entries (trace/select (:trace svc) query))))

(defn- heard
  "A promise of the first trace event of SVC that PRED accepts from now on."
  [svc pred]
  (let [p (promise)]
    (trace/subscribe! (:trace svc) p #(when (pred %) (deliver p %)))
    p))

(deftest output-is-visible-while-the-eval-runs
  (let [gate (promise) svc (f/service (f/world {:gates {"stream 1" gate}}))
        part (heard svc #(= :part (:event %)))]
    (sessions/spawn! svc {:dir "/w" :agent "a"})
    (let [res (future (evals/eval! svc {:session "a@w" :code "stream 1"}))]
      (is (deref part 5000 nil))
      (is (= [{:kind :out :text "one\n"}] (:parts (entry-of svc {}))))
      (is (nil? (:outcome (entry-of svc {}))))
      (deliver gate :go)
      (is (:ok? (:ok @res)))
      (is (= [{:kind :out :text "one\ntwo\n"} {:kind :value :text ":streamed"}] (:parts (entry-of svc {}))))
      (is (= :ok (:outcome (entry-of svc {})))))))

(deftest traces-of-two-agents-do-not-mix
  (let [gates {"stream a" (promise) "stream b" (promise)} svc (f/service (f/world {:gates gates}))
        parts (mapv (fn [a] (heard svc #(and (= :part (:event %)) (= a (get-in % [:entry :agent]))))) ["a" "b"])]
    (doseq [a ["a" "b"]] (sessions/spawn! svc {:dir "/w" :agent a}))
    (let [runs (mapv #(future (evals/eval! svc {:session (str % "@w") :code (str "stream " %)})) ["a" "b"])]
      (is (every? #(deref % 5000 nil) parts) "both run at once")
      (run! #(deliver % :go) (vals gates))
      (run! deref runs)
      (doseq [a ["a" "b"]]
        (let [{:keys [entries total]} (trace/select (:trace svc) {:session (str a "@w")})]
          (is (= [1 (str "stream " a) a] [total (:code (first entries)) (:agent (first entries))]))
          (is (= "one\ntwo\n" (:text (first (:parts (first entries)))))))))))

(deftest every-way-an-eval-ends-is-traced
  (let [w (f/world {:gates {"block 1" (promise)}}) svc (f/service w)]
    (sessions/spawn! svc {:dir "/w" :agent "a"})
    (testing "an exception"
      (evals/eval! svc {:session "a@w" :code "(boom)"})
      (is (= [:error "class Boom"] ((juxt :outcome :reason) (entry-of svc {:text "boom"})))))
    (testing "a wire that throws"
      (is (thrown? Exception (evals/eval! svc {:session "a@w" :code "(throw-in-wire)"})))
      (is (= :lost (:outcome (entry-of svc {:text "throw-in-wire"})))))
    (testing "a turn that never came"
      (sessions/spawn! svc {:dir "/w" :agent "b"})
      (sessions/lease! svc {:session "b@w" :agent "b" :ttl-ms 1000000})
      (evals/eval! svc {:session "a@w" :code "(late)" :timeout-ms 0})
      (let [{:keys [outcome reason parts]} (entry-of svc {:text "late"})]
        (is (= [:lost []] [outcome parts]))
        (is (str/includes? reason "b holds the lease"))))
    (testing "a caller without a name has no session, and no transcript"
      (sessions/release! svc {:session "b@w" :agent "b"})
      (evals/eval! svc {:dir "/w" :code "12"})
      (is (nil? (:session (entry-of svc {:text "12"})))))))

(deftest pool-events-carry-only-the-trace-id
  (let [svc (f/service (f/world))]
    (sessions/spawn! svc {:dir "/w" :agent "a"})
    (evals/eval! svc {:session "a@w" :code ":my-code"})
    (let [event (peek @(:ring (:bus svc)))]
      (is (= (:id (entry-of svc {})) (:trace event)))
      (is (not (str/includes? (pr-str event) "my-code")))))
  (testing "and none when the trace is off"
    (let [svc (f/service (f/world) {:repl/trace? false})]
      (sessions/spawn! svc {:dir "/w" :agent "a"})
      (is (:ok? (:ok (evals/eval! svc {:session "a@w" :code "1"}))))
      (is (nil? (:trace (peek @(:ring (:bus svc)))))))))

;; -----------------------------------------------------------------------------
;; Files
;; -----------------------------------------------------------------------------

(defn- mode [path]
  (PosixFilePermissions/toString
   (Files/getPosixFilePermissions (.toPath (io/file path)) (make-array LinkOption 0))))

(deftest a-transcript-is-private-bounded-and-goes-with-its-session
  (let [dir (io/file (temp-dir) "trace") files (file/files dir 200) store (trace/store limits)
        path #(file/path-of files %) names #(set (.list dir))]
    (trace/subscribe! store :file #(file/write! files %))
    (told! store "1" "a@w" "(f)" [:out "hi\n"])
    (told! store "2" "../../b/c" "(g)")
    (told! store "3" nil "(nobody)")
    (is (= ["rwx------" "rw-------"] [(mode dir) (mode (path "a@w"))]))
    (is (= (view/entry-text (first (:entries (trace/select store {:id "1"})))) (slurp (path "a@w"))))
    (testing "no session name leaves the directory"
      (is (= 2 (count (names))))
      (is (= dir (.getParentFile (io/file (path "../../b/c"))))))
    (testing "a long one starts anew, at an eval"
      (dotimes [n 9] (told! store (str "n" n) "a@w" "(some code that takes room)"))
      (is (> 400 (.length (io/file (path "a@w")))))
      (is (str/starts-with? (slurp (path "a@w")) ";; earlier evals dropped\n\n;; ")))
    (testing "only the sessions that remain keep theirs; the rest of an eval brings none back"
      (trace/begin! store {:id "last" :code "(slow)" :at 1 :session "a@w"})
      (file/retain! files (constantly ["../../b/c"]))
      (trace/part! store "last" {:kind :out :text "late"})
      (trace/end! store "last" {:at 2 :outcome :lost})
      (is (= 1 (count (names))))
      (is (not (.exists (io/file (path "a@w"))))))
    (testing "switched off"
      (is (nil? (file/path-of nil "a@w")))
      (is (nil? (file/write! nil {:event :started :entry {:session "a"}})))
      (is (nil? (file/retain! nil (constantly nil)))))))
