(ns hive-repl.process
  "ILauncher over the clojure CLI. The JVM announces its own port and pid in a
   log file, so a wrapper script between us and it changes nothing, and the
   JVM outlives a host that stops reading. It carries -Dhive.repl.id=<id>,
   which with its pid and start instant is the proof of ownership."
  (:require [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [hive-dsl.result :as r]
            [hive-repl.ports :as ports]
            [hive-repl.procfs :as procfs])
  (:import (java.io File)
           (java.lang ProcessBuilder$Redirect ProcessHandle)
           (java.util.concurrent TimeUnit)))

(def ready-prefix "hive-repl-ready ")

(def id-property "hive.repl.id")

(def host-property
  "System property of a pooled JVM naming the pid of the host that owns it."
  "hive.repl.host")

(def server-alias :hive-repl/server)

(defn server-form
  "The form a pooled JVM runs: start nREPL on an ephemeral loopback port with
   MIDDLEWARE (symbol strings; a var holding a list is expanded), announce it,
   park. HOST-PID is the process that owns it, kept in `host-property`, where
   an adopting host writes its own. The JVM exits when it finds no owner before
   it announced itself, or none for ORPHAN-MS afterwards."
  [middleware host-pid orphan-ms]
  (list 'do
        '(require 'nrepl.server)
        (list 'System/setProperty host-property (str host-pid))
        (list 'let ['expand '(fn expand [s]
                               (let [v (requiring-resolve s)]
                                 (if (sequential? @v) (mapcat expand @v) [v])))
                    'owned? (list 'fn []
                                  (list '.isPresent
                                        (list 'java.lang.ProcessHandle/of
                                              (list 'Long/parseLong (list 'System/getProperty host-property)))))
                    'mws (list 'vec (list 'mapcat 'expand (list 'quote (mapv symbol middleware))))
                    'server '(nrepl.server/start-server
                              :bind "127.0.0.1" :port 0
                              :handler (apply nrepl.server/default-handler mws))]
              '(when-not (owned?) (System/exit 1))
              (list 'println (str/trim ready-prefix)
                    '(pr-str {:port (:port server) :pid (.pid (java.lang.ProcessHandle/current))}))
              '(flush)
              (list 'loop ['alone 0]
                    (list 'when (list '>= 'alone orphan-ms) '(System/exit 0))
                    (let [every (max 250 (min 30000 (quot orphan-ms 4)))]
                      (list 'do
                            (list 'Thread/sleep every)
                            (list 'recur (list 'if '(owned?) 0 (list '+ 'alone every)))))))))

(defn- merge-deps [a b]
  (merge-with (fn [x y] (if (and (map? x) (map? y)) (merge x y) y)) a b))

(defn sdeps
  "The -Sdeps map: the project's LOCAL-DEPS, the config's extra deps, nREPL and
   the alias whose main-opts replace those of every alias before it."
  [local-deps config host-pid]
  (let [{:repl/keys [extra-deps nrepl-version middleware idle-ms]} config]
    (-> (or local-deps {})
        (merge-deps {:deps (or extra-deps {})})
        (merge-deps {:deps    {'nrepl/nrepl {:mvn/version nrepl-version}}
                     :aliases {server-alias
                               {:main-opts ["-e" (pr-str (server-form middleware host-pid idle-ms))]}}}))))

(defn- size-bytes
  "Bytes in a JVM size (`2g`, `512m`, `1000`), or nil."
  [s]
  (when-let [[_ n unit] (re-matches #"(\d+)([kmgtKMGT]?)" (str s))]
    (* (bigint n) (case (str/lower-case unit) "" 1 "k" 1024 "m" 1048576 "g" 1073741824 "t" 1099511627776))))

(defn- last-value
  "What follows PREFIX in the last of OPTS that starts with it, or nil."
  [prefix opts]
  (some->> opts (filter #(str/starts-with? % prefix)) last (#(subs % (count prefix)))))

(defn lowered-heap
  "The -J options that lower an initial or soft heap set by ALIAS-OPTS to the
   heap ceiling in force: the -Xmx in EXTRAS, else HEAP. The JVM refuses to
   start with either above -Xmx. What EXTRAS set themselves is left as asked."
  [heap alias-opts extras]
  (let [xmx (or (last-value "-J-Xmx" extras) heap)
        cap (size-bytes xmx)]
    (vec (for [prefix ["-Xms" "-XX:SoftMaxHeapSize="]
               :let   [size (size-bytes (last-value prefix alias-opts))]
               :when  (and cap size (> size cap) (not (last-value (str "-J" prefix) extras)))]
           (str "-J" prefix xmx)))))

(defn alias-opts
  "The :jvm-opts of ALIASES (names) in DEPS maps, in the order they apply; of
   two maps that define an alias the later one counts."
  [aliases & deps]
  (let [defined (apply merge (map #(when (map? %) (:aliases %)) deps))]
    (into [] (comp (mapcat #(:jvm-opts (get defined (keyword %)))) (filter string?)) aliases)))

(defn argv
  "The command that starts the JVM of SPEC. The heap cap and EXTRAS follow the
   aliases' own JVM options (ALIAS-OPTS), so they win."
  [{:keys [id heap aliases extras alias-opts]} deps]
  (-> ["clojure" (str "-J-Xmx" heap) "-J-Djdk.attach.allowAttachSelf=true"
       (str "-J-D" id-property "=" id)]
      (into (lowered-heap heap alias-opts extras))
      (into extras)
      (into ["-Sdeps" (binding [*print-namespace-maps* false] (pr-str deps))
             (str "-M" (apply str (map #(str ":" %) (concat aliases [(subs (str server-alias) 1)]))))])))

(defn parse-ready
  "{:port :pid} from the log TEXT of a JVM that is up, else nil."
  [text]
  (some (fn [line]
          (when (str/starts-with? line ready-prefix)
            (let [v (try (edn/read-string (subs line (count ready-prefix))) (catch Exception _ nil))]
              (when (and (map? v) (int? (:port v)) (int? (:pid v))) v))))
        (str/split-lines (str text))))

(defn- slurp-safe [f] (try (slurp f) (catch java.io.IOException _ "")))

(defn- log-tail [f]
  (->> (str/split-lines (slurp-safe f)) (take-last 15) (str/join "\n")))

(defn- handle ^ProcessHandle [pid]
  (when pid (.orElse (ProcessHandle/of (long pid)) nil)))

(defn- start-ms [^ProcessHandle h]
  (when-let [^java.time.Instant at (some-> h .info .startInstant (.orElse nil))]
    (.toEpochMilli at)))

(defn- command-line [pid]
  (or (not-empty (procfs/text (str "/proc/" pid "/cmdline")))
      (some-> (handle pid) .info .commandLine (.orElse nil))))

(defn- kill-tree! [^Process p]
  (doseq [^ProcessHandle h (iterator-seq (.iterator (.descendants p)))] (.destroyForcibly h))
  (.destroyForcibly p))

(defn- await-ready [^Process p log deadline]
  (loop []
    (or (when-let [ready (parse-ready (slurp-safe log))] (r/ok ready))
        (when-not (.isAlive p)
          (r/err :repl/launch-failed {:message (str "the JVM exited with " (.exitValue p)
                                                    " before its nREPL was up\n" (log-tail log))}))
        (when (< deadline (System/currentTimeMillis))
          (r/err :repl/launch-timeout {:message (str "the JVM announced no nREPL in time\n" (log-tail log))}))
        (do (Thread/sleep 100) (recur)))))

(defn- deps-in [dir file-name]
  (let [f (io/file dir file-name)]
    (when (.isFile f) (edn/read-string {:default (fn [_ v] v)} (slurp f)))))

(defrecord ClojureLauncher [config log-dir]
  ports/ILauncher
  (launch! [_ {:keys [id dir aliases] :as spec}]
    (try
      (let [log  (io/file log-dir (str id ".log"))
            _    (io/make-parents log)
            deps (sdeps (deps-in dir "local.deps.edn") config (.pid (ProcessHandle/current)))
            spec (assoc spec :alias-opts (alias-opts aliases (deps-in dir "deps.edn") deps))
            pb   (doto (ProcessBuilder. ^java.util.List (argv spec deps))
                   (.directory (io/file dir))
                   (.redirectErrorStream true)
                   (.redirectInput (ProcessBuilder$Redirect/from (File. "/dev/null")))
                   (.redirectOutput (ProcessBuilder$Redirect/to log)))
            p    (.start pb)
            up   (await-ready p log (+ (System/currentTimeMillis) (:repl/launch-timeout-ms config)))]
        (cond
          (r/err? up) (do (kill-tree! p) up)

          (contains? (:repl/forbidden-ports config) (:port (:ok up)))
          (do (kill-tree! p)
              (r/err :repl/forbidden-port {:message (str "the JVM bound the reserved port " (:port (:ok up)))}))

          :else
          (let [{:keys [port pid]} (:ok up)]
            (r/ok {:port port :pid pid :proc-start (start-ms (handle pid)) :log (str log)}))))
      (catch Exception e
        (r/err :repl/launch-failed {:message (str "cannot start a JVM in " dir ": " (ex-message e))}))))

  (standing [_ {:keys [id pid proc-start]}]
    (let [h (handle pid)]
      (cond
        (or (nil? h) (not (.isAlive h)))    :gone
        (nil? proc-start)                   :unproven
        (not= proc-start (start-ms h))      :gone
        (some-> (command-line pid)
                (str/includes? (str "-D" id-property "=" id))) :ours
        :else                               :unproven)))

  (stop! [this {:keys [pid] :as jvm}]
    (let [s (ports/standing this jvm)]
      (if (not= :ours s)
        (r/ok {:stopped? (= :gone s) :standing s})
        (let [h (handle pid)]
          (.destroy h)
          (when-not (try (.get (.onExit h) 5 TimeUnit/SECONDS) true
                         (catch java.util.concurrent.TimeoutException _ false))
            (when (= :ours (ports/standing this jvm))
              (.destroyForcibly h)
              (try (.get (.onExit h) 5 TimeUnit/SECONDS) (catch java.util.concurrent.TimeoutException _ nil))))
          (r/ok {:stopped? (not (.isAlive h)) :standing :ours}))))))

(defn launcher [config log-dir] (->ClojureLauncher config log-dir))
