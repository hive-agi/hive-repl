(ns hive-repl.host
  "IHost and ILedger over this machine."
  (:require [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [hive-repl.ports :as ports]
            [hive-repl.procfs :as procfs]
            [hive-spi.worktree.registry :as liveness])
  (:import (java.io File RandomAccessFile)
           (java.net InetSocketAddress Socket)
           (java.nio.channels FileLock OverlappingFileLockException)
           (java.nio.file AtomicMoveNotSupportedException CopyOption FileVisitOption Files Path StandardCopyOption)
           (java.security MessageDigest)))

(defn- sha256 [^String s]
  (let [d (.digest (MessageDigest/getInstance "SHA-256") (.getBytes s "UTF-8"))]
    (apply str (map #(format "%02x" %) d))))

(defn- answers? [port]
  (with-open [s (Socket.)]
    (try (.connect s (InetSocketAddress. "127.0.0.1" (int port)) 500) true
         (catch java.io.IOException _ false))))

(defn- port-file ^File [dir] (io/file dir ".nrepl-port"))

(defn- named-port [^File f]
  (when (.isFile f)
    (let [n (parse-long (str/trim (slurp f)))]
      (when (and n (< 0 n 65536)) n))))

(defn root-of
  "The nearest directory at or above DIR with a deps.edn, not leaving DIR's
   git tree; DIR itself when there is none."
  [^File dir]
  (loop [d dir]
    (cond
      (nil? d)                         dir
      (.isFile (io/file d "deps.edn")) d
      (.exists (io/file d ".git"))     dir
      :else                            (recur (.getParentFile d)))))

(defrecord MachineHost []
  ports/IHost
  (now [_] (System/currentTimeMillis))
  (free-mb [_] (procfs/kb-line-mb (procfs/text "/proc/meminfo") "MemAvailable:"))
  (project-root [_ dir]
    (when-not (str/blank? dir)
      (let [f (.getCanonicalFile (io/file dir))]
        (when (.isDirectory f) (str (root-of f))))))
  (project-deps [_ root]
    (let [texts (mapv (fn [n] (let [f (io/file root n)] (if (.isFile f) (slurp f) "")))
                      ["deps.edn" "local.deps.edn"])
          edn   (try (edn/read-string {:default (fn [_ v] v)} (first texts))
                     (catch Exception _unreadable-deps nil))]
      {:hash    (sha256 (str/join "\u0000" texts))
       :aliases (into #{} (map #(subs (str %) 1)) (keys (:aliases edn)))}))
  (rss-mb [_ pid]
    (procfs/kb-line-mb (procfs/text (str "/proc/" pid "/status")) "VmRSS:"))
  (owner-status [_ owner] (liveness/owner-status owner))
  (publish-port! [_ dir port]
    (let [f (port-file dir) current (named-port f)]
      (when-not (and current (answers? current))
        (spit f (str port))
        true)))
  (retract-port! [_ dir port]
    (let [f (port-file dir)]
      (when (= port (named-port f)) (.delete f)))))

(defn machine [] (->MachineHost))

;; -----------------------------------------------------------------------------
;; Ledger
;; -----------------------------------------------------------------------------

(def ledger-keys
  [:id :key :dir :aliases :heap :port :pid :proc-start :log :started-at :owned? :published?])

(defn instance-name []
  (or (System/getProperty "hive.mcp.instance") (System/getenv "HIVE_MCP_INSTANCE") "default"))

(defn default-state-dir []
  (str (io/file (or (System/getenv "XDG_STATE_HOME")
                    (str (System/getProperty "user.home") "/.local/state"))
                "hive-repl" (instance-name))))

(defn- try-lock
  "[RandomAccessFile FileLock] on DIR/owner.lock, or nil when held elsewhere."
  [dir]
  (let [f (io/file dir "owner.lock")]
    (io/make-parents f)
    (let [raf (RandomAccessFile. f "rw")]
      (if-let [lock (try (.tryLock (.getChannel raf)) (catch OverlappingFileLockException _ nil))]
        [raf lock]
        (do (.close raf) nil)))))

(defn- move! [^File from ^File to]
  (let [opts (fn [& xs] (into-array CopyOption xs))]
    (try (Files/move (.toPath from) (.toPath to)
                     (opts StandardCopyOption/ATOMIC_MOVE StandardCopyOption/REPLACE_EXISTING))
         (catch AtomicMoveNotSupportedException _
           (Files/move (.toPath from) (.toPath to) (opts StandardCopyOption/REPLACE_EXISTING))))))

(defrecord FileLedger [dir lock]
  ports/ILedger
  (load-jvms [_]
    (let [f (io/file dir "jvms.edn")]
      (if (.isFile f)
        (try (vec (edn/read-string (slurp f))) (catch Exception _corrupt [])) 
        [])))
  (save-jvms! [this jvms]
    (locking this
      (let [f (io/file dir "jvms.edn") tmp (io/file dir "jvms.edn.tmp")]
        (io/make-parents f)
        (spit tmp (pr-str (mapv #(select-keys % ledger-keys) jvms)))
        (move! tmp f)))
    nil)
  (release! [_]
    (let [[^RandomAccessFile raf ^FileLock l] lock]
      (when (and l (.isValid l)) (.release l))
      (when raf (.close raf)))
    nil))

(defn- delete-tree!
  "Delete D and what is in it, never what a link in it points to."
  [^File d]
  (with-open [paths (Files/walk (.toPath d) (make-array FileVisitOption 0))]
    (run! (fn [^Path p] (Files/deleteIfExists p)) (reverse (iterator-seq (.iterator paths))))))

(defn ledger
  "A FileLedger over DIR, holding also what crashed sibling hosts left there.
   When another live host owns DIR, one over a directory of this process, so
   two hosts never adopt each other's JVMs."
  [dir]
  (if-let [lock (try-lock dir)]
    (let [main (->FileLedger dir lock)]
      (doseq [^File d (.listFiles (io/file dir))
              :when (and (.isDirectory d) (str/starts-with? (.getName d) "pid-"))]
        (when-let [abandoned (try-lock (str d))]
          (let [left (->FileLedger (str d) abandoned)]
            (ports/save-jvms! main (into (ports/load-jvms main) (ports/load-jvms left)))
            (ports/release! left)
            (delete-tree! d))))
      main)
    (let [own (str (io/file dir (str "pid-" (.pid (java.lang.ProcessHandle/current))
                                     "-" (subs (str (random-uuid)) 0 8))))]
      (->FileLedger own (try-lock own)))))
