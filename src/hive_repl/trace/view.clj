(ns hive-repl.trace.view
  "Trace entries for a reader: REPL text, whole or event by event, and a
   neutral hive-vessel document. The text of an entry is the text of its
   events, one after the other."
  (:require [clojure.string :as str]
            [hive-repl.trace :as trace]
            [hive-vessel.doc :as d]
            [hive-vessel.schema :as doc-schema]
            [malli.core :as m])
  (:import (java.time Instant ZoneId)
           (java.time.format DateTimeFormatter)))

(def ^:private clock (DateTimeFormatter/ofPattern "HH:mm:ss"))

(defn- time-of [at]
  (.format ^DateTimeFormatter clock (.atZone (Instant/ofEpochMilli at) (ZoneId/systemDefault))))

(defn- title [{:keys [started-at agent session jvm]}]
  (str (time-of started-at) "  " (or session (str (or agent "anonymous") " (temporary session)"))
       (when jvm (str "  on " jvm))))

(defn- prompt [{:keys [ns code]}] (str ns "=> " code))

(defn- part-line [{:keys [kind text]}] (str (if (= :value kind) "=> " "! ") text))

(defn- ending
  "How ENTRY ended, or that it still runs."
  [{:keys [outcome ms reason cut parts]}]
  (str (if outcome (str (name outcome) ", " ms " ms") "running")
       (when (and reason (not= reason (:text (peek parts)))) (str ": " reason))
       (when (pos? cut) (str ", " cut " characters not kept"))))

;; -----------------------------------------------------------------------------
;; Text
;; -----------------------------------------------------------------------------

(defn- part-text [fresh? {:keys [kind text] :as part}]
  (if (contains? #{:out :err} kind)
    text
    (str (when-not fresh? "\n") (part-line part) "\n")))

(defn- head-text [entry] (str ";; " (title entry) "\n" (prompt entry) "\n"))

(defn- foot-text [{:keys [parts] :as entry}]
  (str (when-not (trace/fresh-line? parts) "\n") ";; " (ending entry) "\n\n"))

(defn event-text
  "What a trace Event adds to a transcript."
  [{:keys [event entry part fresh?]}]
  (case event
    :started (head-text entry)
    :part    (if (= "" (:text part)) "" (part-text fresh? part))
    :ended   (foot-text entry)))

(defn entry-text [{:keys [parts] :as entry}]
  (str (head-text entry)
       (:text (reduce (fn [{:keys [seen text]} part]
                        {:seen (conj seen part) :text (str text (part-text (trace/fresh-line? seen) part))})
                      {:seen [] :text ""} parts))
       (foot-text entry)))

(defn text [entries] (str/trimr (str/join (map entry-text entries))))

;; -----------------------------------------------------------------------------
;; Document
;; -----------------------------------------------------------------------------

(def shown-lines
  "Lines of one part a document shows; the last ones."
  40)

(defn- tail [s]
  (let [lines (str/split-lines s) hidden (- (count lines) shown-lines)]
    (str/join "\n" (cond->> (take-last shown-lines lines)
                     (pos? hidden) (cons (str "[" hidden " lines above]"))))))

(defn- part-block [{:keys [kind text] :as part}]
  (case kind
    :out   (d/code (tail text) "text")
    :err   (d/para (tail text) :warn)
    :value (d/code (tail (part-line part)) "clojure")
    :ex    (d/para (part-line part) :error)))

(defn blocks
  "ENTRIES as document blocks, in their order."
  [entries]
  (into []
        (mapcat (fn [{:keys [outcome parts] :as entry}]
                  (-> [(d/heading (title entry) 3) (d/code (prompt entry) "clojure")]
                      (into (map part-block) parts)
                      (conj (d/para (ending entry) (case outcome nil :info :ok :muted :error))))))
        entries))

(defn log-doc
  "ENTRIES as a document named NM, the newest last."
  [nm entries]
  (apply d/doc nm (or (seq (blocks entries)) [(d/para "nothing evaluated yet" :muted)])))

(m/=> event-text [:=> [:cat trace/Event] :string])
(m/=> entry-text [:=> [:cat trace/Entry] :string])
(m/=> log-doc [:=> [:cat :string [:sequential trace/Entry]] doc-schema/Doc])
