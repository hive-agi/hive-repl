(ns hive-repl.trace.export
  "Sends each ended eval, as a span, to the telemetry backend the config names.
   Off without one. The thread of an eval only puts its span in a bounded
   queue: a slow or dead backend costs dropped spans, never an eval."
  (:require [hive-repl.trace.span :as span]
            [hive-ttracking.trace.context :as ctx]
            [hive-ttracking.trace.export :as export]
            [hive-ttracking.trace.export.queued :as queued]
            [hive-ttracking.trace.port :as port]))

(def ^:private who {:otlp/service "hive-repl" :otlp/scope "hive.repl"})

(defn- refuse [message exporter]
  (throw (ex-info message {:problems [[[:repl/export] (:exporter/kind exporter)]]})))

(defn open
  "The exporter :repl/export describes, behind its queue, or nil without one.
   Throws when it cannot work."
  [{:repl/keys [trace? export]}]
  (when export
    (when-not trace? (refuse ":repl/export needs :repl/trace?" export))
    (let [answer (export/open (merge who export))]
      (when-not (port/ok? answer) (refuse (get-in answer [:error :message]) export))
      (queued/queued (:ok answer) {:name "hive-repl-export"}))))

(defn follow
  "What to do with each trace event to keep EXPORTER fed. An eval whose caller
   does not sample its trace is not sent."
  [exporter opts]
  (fn [{:keys [event entry]}]
    (when (and (= :ended event) (ctx/sampled? (:parent entry)))
      (port/-export! exporter [(span/->span entry opts)]))))

(def close-timeout-ms 3000)

(defn close!
  "Send what is held, then stop."
  [exporter]
  (when exporter (port/-close! exporter close-timeout-ms))
  nil)

(defn status
  "How many spans were sent, dropped, refused; nil when off."
  [exporter]
  (when exporter (port/-status exporter)))
