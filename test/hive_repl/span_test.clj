(ns hive-repl.span-test
  "Evals as OpenTelemetry spans: the projection, and its way out of the pool."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing use-fixtures]]
            [hive-addon.protocol :as proto]
            [hive-addon.registry.commands :as commands]
            [hive-repl.addon :as addon]
            [hive-repl.config :as config]
            [hive-repl.fakes :as f]
            [hive-repl.mask :as mask]
            [hive-repl.trace :as trace]
            [hive-repl.trace.export :as export]
            [hive-repl.trace.span :as span]
            [hive-spi.cider.registry :as registry]
            [hive-ttracking.trace.export :as exporters]
            [hive-ttracking.trace.export.queued :as queued]
            [hive-ttracking.trace.port :as port]
            [hive-ttracking.trace.span :as otel]
            [malli.core :as m]))

(defn- clean [t]
  (let [reset! #(do (registry/reset-registry!) (commands/clear!) (commands/clear-branches!))]
    (reset!)
    (try (t) (finally (reset!)))))

(use-fixtures :each clean)

(def ^:private id "0af76519-16cd-43dd-8448-eb211c80319c")
(def ^:private parent {:trace-id "4bf92f3577b34da6a3ce929d0e0e4736" :span-id "00f067aa0ba902b7" :flags "01"})
(def ^:private header "00-4bf92f3577b34da6a3ce929d0e0e4736-00f067aa0ba902b7-01")

(defn- entry
  "The trace entry of one whole eval."
  [what outcome & [reason]]
  (let [store (trace/store {:max-entries 9 :max-chars 100000 :entry-chars 50000})]
    (trace/begin! store (merge {:id id :code "(f {:password \"hunter2\"})" :at 10 :agent "ling-1" :session "ling-1@w"
                                :jvm "j" :dir "/w"} what))
    (trace/part! store id {:kind :out :text (str/join (repeat 3000 "x"))})
    (trace/part! store id {:kind :value :text "7"})
    (trace/end! store id {:at 25 :outcome outcome :reason reason})
    (first (:entries (trace/select store {})))))

(deftest an-eval-is-a-span-named-by-its-own-id
  (let [s (span/->span (entry {} :ok) {})]
    (is (m/validate otel/Span s) (pr-str (m/explain otel/Span s)))
    (is (= ["0af7651916cd43dd8448eb211c80319c" "8448eb211c80319c" nil]
           ((juxt :trace-id :span-id :parent-id) s))
        "the trace id leads back to `repl log id=`")
    (is (= ["repl eval" :repl/eval 10 25 :ok "ling-1"] ((juxt :name :type :start :end :status :actor) s)))
    (is (= {:hive.repl.eval.id id :hive.repl.session "ling-1@w" :hive.repl.jvm "j" :hive.repl.dir "/w"
            :hive.repl.ns "user" :hive.repl.outcome :ok :hive.repl.output.chars 3000}
           (:attrs s))
        "and no code or output")))

(deftest the-caller-s-span-is-its-parent
  (let [s (span/->span (entry {:parent parent :kind :load-file} :ok) {})]
    (is (m/validate otel/Span s))
    (is (= [(:trace-id parent) "8448eb211c80319c" (:span-id parent) "repl load-file"]
           ((juxt :trace-id :span-id :parent-id :name) s)))))

(deftest text-is-sent-only-when-asked-for-masked-and-short
  (let [attrs (:attrs (span/->span (entry {} :ok) {:text? true}))]
    (is (= (str "(f {:password \"" mask/redacted "\"})") (:hive.repl.code attrs)))
    (is (str/includes? (:hive.repl.output attrs) (str "[1000 more characters: repl log id=" id "]\n7")))))

(deftest a-failed-eval-is-a-failed-span
  (doseq [outcome [:error :timeout :lost]]
    (is (= :error (:status (span/->span (entry {} outcome) {}))) outcome))
  (let [s (span/->span (entry {} :lost "{:token \"abcdef\"} gone") {})]
    (is (str/ends-with? (get-in s [:error :message]) "gone"))
    (is (not (str/includes? (pr-str s) "abcdef")))))

(deftest export-is-off-unless-configured
  (is (nil? (export/open (config/build {}))))
  (is (nil? (export/status nil)))
  (is (thrown-with-msg? Exception #"needs :repl/trace"
                        (export/open (config/build {:repl/trace? false :repl/export {:exporter/kind :memory}}))))
  (is (thrown-with-msg? Exception #"no span exporter of kind :nope"
                        (export/open (config/build {:repl/export {:exporter/kind :nope}}))))
  (is (thrown-with-msg? Exception #"invalid hive-repl config" (config/build {:repl/export {}}))))

;; -----------------------------------------------------------------------------
;; Through the pool
;; -----------------------------------------------------------------------------

(defn- mounted [cfg exporter]
  (let [a (addon/->ReplAddon cfg #(assoc (f/parts (f/world) %) :exporter exporter) (atom {}))]
    (assert (:success? (proto/initialize! a {:repl/tick-ms 0})))
    a))

(defn- code [command & {:as params}]
  ((get-in (commands/get-commands "code") ["repl" :handler])
   (assoc params :command command :directory "/w" :agent_id "a")))

(deftest a-caller-can-see-that-repl-takes-a-traceparent
  (mounted {} nil)
  (is (contains? (get-in (commands/get-commands "code") ["repl" :params]) "traceparent")))

(deftest every-ended-eval-leaves-as-a-span
  (let [batches (atom [])
        a (mounted {} (export/open (config/build {:repl/export {:exporter/kind :memory :memory/atom batches}})))]
    (code "repl eval" :code ":first")
    (code "repl eval" :code "(boom)" :traceparent header)
    (code "repl eval" :code ":third" :traceparent "not a header")
    (code "repl eval" :code ":unsampled" :traceparent (str/replace header "-01" "-00"))
    (is (= 3 (get-in (proto/health a) [:details :export :accepted])))
    (proto/shutdown! a)
    (let [spans (into [] cat @batches)]
      (is (= 3 (count spans)) "a shutdown delivers what is held")
      (is (every? #(m/validate otel/Span %) spans))
      (is (= [nil (:span-id parent) nil] (map :parent-id spans)))
      (is (= [:ok :error :ok] (map :status spans)))
      (is (not (str/includes? (pr-str spans) ":first"))))))

(deftest code-is-sent-when-the-config-says-so
  (let [batches (atom [])
        a (mounted {:repl/export-code? true}
                   (queued/queued (:ok (exporters/open {:exporter/kind :memory :memory/atom batches}))))]
    (code "repl eval" :code ":first")
    (proto/shutdown! a)
    (is (= [":first" ":first"] ((juxt :hive.repl.code :hive.repl.output) (:attrs (ffirst @batches)))))))

(deftest a-dead-backend-does-not-hold-an-eval
  (let [entered (promise) gate (promise)
        a (mounted {} (queued/queued (reify port/ISpanExporter
                                       (-export! [_ ss] (deliver entered true) (deref gate 5000 nil)
                                         (port/refusal :export/unreachable (str "lost " (count ss)))))
                                     {:batch 1}))]
    (code "repl eval" :code "1")
    (is (deref entered 5000 false) "the exporter is stuck now")
    (is (str/includes? (:text (code "repl eval" :code "2")) "=> 2"))
    (deliver gate true)
    (proto/shutdown! a)))
