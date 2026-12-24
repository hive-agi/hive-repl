(ns hive-repl.remote
  "The code pooled JVMs are asked to run on our behalf, and how nREPL
   responses read. Pure: source strings and data."
  (:require [clojure.edn :as edn]
            [clojure.string :as str]
            [hive-repl.process :as process]
            [malli.core :as m]))

(def identity-code
  (str "[(System/getProperty \"user.dir\") (System/getProperty \""
       process/id-property "\") (.pid (java.lang.ProcessHandle/current))]"))

(defn claim-code
  "Code that makes host process PID the owner of the JVM it runs in."
  [pid]
  (pr-str (list 'System/setProperty process/host-property (str pid))))

(def vitals-code
  "Source of one vitals reading; its value is a Vitals map."
  "(let [mem  (java.lang.management.ManagementFactory/getMemoryMXBean)
      heap (.getHeapMemoryUsage mem)
      os   (java.lang.management.ManagementFactory/getOperatingSystemMXBean)
      gcs  (java.lang.management.ManagementFactory/getGarbageCollectorMXBeans)
      mb   (fn [n] (quot n 1048576))
      sum  (fn [f] (reduce + (map (fn [g] (max 0 (f g))) gcs)))]
  {:heap-used-mb (mb (.getUsed heap))
   :heap-max-mb  (mb (.getMax heap))
   :non-heap-mb  (mb (.getUsed (.getNonHeapMemoryUsage mem)))
   :gc-count     (sum (fn [^java.lang.management.GarbageCollectorMXBean g] (.getCollectionCount g)))
   :gc-ms        (sum (fn [^java.lang.management.GarbageCollectorMXBean g] (.getCollectionTime g)))
   :threads      (.getThreadCount (java.lang.management.ManagementFactory/getThreadMXBean))
   :classes      (.getLoadedClassCount (java.lang.management.ManagementFactory/getClassLoadingMXBean))
   :cpu-ms       (when (instance? com.sun.management.OperatingSystemMXBean os)
                   (quot (.getProcessCpuTime ^com.sun.management.OperatingSystemMXBean os) 1000000))
   :uptime-ms    (.getUptime (java.lang.management.ManagementFactory/getRuntimeMXBean))})")

(def Vitals
  [:map
   [:heap-used-mb :int] [:heap-max-mb :int] [:non-heap-mb :int]
   [:gc-count :int] [:gc-ms :int] [:threads :int] [:classes :int]
   [:cpu-ms [:maybe :int]] [:uptime-ms :int]
   [:rss-mb {:optional true} [:maybe :int]]
   [:cpu-pct {:optional true} [:maybe :int]]
   [:at {:optional true} :int]])

(defn cpu-pct
  "CPU use between two vitals readings, in percent of one core, or nil."
  [before after]
  (let [wall (- (:uptime-ms after) (:uptime-ms before 0))]
    (when (and before (:cpu-ms before) (:cpu-ms after) (pos? wall))
      (max 0 (quot (* 100 (- (:cpu-ms after) (:cpu-ms before))) wall)))))

(defn apropos-code
  "Code answering the public vars whose name contains TEXT."
  [text]
  (str "(do (require 'clojure.repl) (vec (clojure.repl/apropos " (pr-str (str text)) ")))"))

(defn load-file-code [path] (str "(load-file " (pr-str (str path)) ")"))

(defn value
  "The last value of RESPONSES read as EDN, or nil."
  [responses]
  (when-let [v (last (keep :value responses))]
    (try (edn/read-string {:default (fn [_ x] x)} v)
         (catch RuntimeException _not-edn nil))))

(defn- clip [s limit]
  (if (<= (count s) limit)
    s
    (str (subs s 0 limit) "\n[" (- (count s) limit) " more characters cut]")))

(defn parts
  "What one response MSG says, in reading order: [{:kind :text}]."
  [msg]
  (into [] (keep (fn [kind] (when-let [s (get msg kind)] {:kind kind :text (str s)})))
        [:out :err :value :ex]))

(defn answer
  "One eval's RESPONSES as {:ok? :out :err :values :ns :ex}, out and err cut
   at LIMIT characters."
  [responses limit]
  (let [has? (fn [s] (some (fn [m] (some #(= s (name %)) (:status m))) responses))
        ex   (some :ex responses)]
    {:ok?    (not (or ex (has? "eval-error") (has? "interrupted") (has? "namespace-not-found")))
     :out    (clip (str/join (keep :out responses)) limit)
     :err    (clip (str/join (keep :err responses)) limit)
     :values (mapv #(clip % limit) (keep :value responses))
     :ns     (last (keep :ns responses))
     :ex     (or ex
                 (when (has? "interrupted") "interrupted")
                 (when (has? "namespace-not-found") "namespace not found"))}))

(defn render
  "ANSWER as text: output, errors, then one `=> value` line per form."
  [{:keys [out err values ex]}]
  (let [parts (remove str/blank?
                      [(str/trimr out) (str/trimr err)
                       (str/join "\n" (map #(str "=> " %) values))
                       (when ex (str "! " ex))])]
    (if (seq parts) (str/join "\n" parts) "=> nil")))

(m/=> answer [:=> [:cat [:sequential :map] :int]
              [:map [:ok? :boolean] [:out :string] [:err :string] [:values [:vector :string]]]])
(m/=> render [:=> [:cat [:map [:out :string] [:err :string] [:values [:sequential :string]]]] :string])
