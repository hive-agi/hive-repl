(ns hive-repl.trace.span
  "An ended eval as an OpenTelemetry span: who ran it, where, for how long and
   how it ended. Code and output are left out unless asked for. Pure.

   The ids come from the eval's own, a UUID: without its dashes it is the trace
   id of an eval that has no parent, and its second half is the span id. So a
   trace in Tempo leads back to `repl log id=`, and the other way round."
  (:require [clojure.string :as str]
            [hive-repl.mask :as mask]
            [hive-repl.trace :as trace]
            [hive-ttracking.trace.span :as span]
            [malli.core :as m]))

(def text-chars
  "Characters of code, and of each part of the output, a span carries."
  2000)

(defn- attrs [{:keys [id session jvm dir ns outcome chars]}]
  (into {} (remove (comp nil? val))
        {:hive.repl.eval.id      id
         :hive.repl.session      session
         :hive.repl.jvm          jvm
         :hive.repl.dir          dir
         :hive.repl.ns           ns
         :hive.repl.outcome      outcome
         :hive.repl.output.chars chars}))

(defn- text-attrs [entry]
  (let [{:keys [code parts]} (trace/brief entry text-chars)]
    {:hive.repl.code   code
     :hive.repl.output (str/join "\n" (map :text parts))}))

(defn ->span
  "The span of ended ENTRY, a child of its :parent when the caller named one.
   With :text? it carries code and output too, as the trace keeps them: masked."
  [{:keys [id kind agent started-at ended-at outcome reason parent] :as entry} {:keys [text?]}]
  (let [hex     (str/replace id "-" "")
        failed? (not= :ok outcome)]
    (cond-> {:trace-id (:trace-id parent hex)
             :span-id  (subs hex 16)
             :name     (str "repl " (name kind))
             :type     (keyword "repl" (name kind))
             :kind     :internal
             :start    started-at
             :end      ended-at
             :status   (if failed? :error :ok)
             :attrs    (cond-> (attrs entry) text? (merge (text-attrs entry)))}
      parent               (assoc :parent-id (:span-id parent))
      agent                (assoc :actor agent)
      (and failed? reason) (assoc :error {:message (mask/mask reason)}))))

(m/=> ->span [:=> [:cat trace/Entry [:map [:text? {:optional true} [:maybe :boolean]]]] span/Span])
