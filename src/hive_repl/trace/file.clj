(ns hive-repl.trace.file
  "A live transcript file per session, for `tail -F` and for editors. Only its
   owner can read it, and it goes away with the session."
  (:require [clojure.string :as str]
            [hive-repl.trace.view :as view])
  (:import (java.net URLEncoder)
           (java.nio.file Files LinkOption OpenOption Path Paths StandardOpenOption)
           (java.nio.file.attribute FileAttribute PosixFilePermissions)))

(def suffix ".log")

(defn files
  "Transcripts under DIR. A file over MAX-BYTES starts anew at the next eval."
  [dir max-bytes]
  {:dir (str dir) :max-bytes max-bytes :lock (Object.)})

(defn- file-name
  "A name no other SESSION gets, and never a path."
  [session]
  (-> (URLEncoder/encode (str session) "UTF-8")
      (str/replace "%3A" ":")
      (str/replace "%40" "@")
      (str suffix)))

(defn- ->path ^Path [dir & more] (Paths/get (str dir) (into-array String more)))

(defn path-of
  "Where SESSION's transcript is, or will be. Nil when files are off."
  [{:keys [dir]} session]
  (when (and dir session) (str (->path dir (file-name session)))))

(defn- exists? [^Path p] (Files/exists p (make-array LinkOption 0)))

(defn- owner-only [permissions]
  (into-array FileAttribute [(PosixFilePermissions/asFileAttribute
                              (PosixFilePermissions/fromString permissions))]))

(defn- put! [^Path p ^String text option]
  (Files/write p (.getBytes text "UTF-8") ^"[Ljava.nio.file.OpenOption;" (into-array OpenOption [option])))

(defn- open! [{:keys [max-bytes dir]} ^Path p]
  (cond
    (not (exists? p))
    (do (Files/createDirectories (->path dir) (owner-only "rwx------"))
        (Files/createFile p (owner-only "rw-------")))
    (< max-bytes (Files/size p))
    (put! p ";; earlier evals dropped\n\n" StandardOpenOption/TRUNCATE_EXISTING)))

(defn write!
  "Add trace EVENT to its session's transcript. Only a starting eval makes the
   file, so what a closed session still says brings none back."
  [{:keys [lock] :as files} {:keys [event entry] :as e}]
  (when-let [path (path-of files (:session entry))]
    (let [p (->path path) text (view/event-text e)]
      (locking lock
        (when (= :started event) (open! files p))
        (when (and (seq text) (exists? p)) (put! p text StandardOpenOption/APPEND)))))
  nil)

(defn retain!
  "Delete the transcripts of all but the sessions that the fn NAMES answers."
  [{:keys [dir lock]} names]
  (when dir
    (locking lock
      (let [wanted (into #{} (map file-name) (names))]
        (doseq [^java.io.File f (.listFiles (.toFile (->path dir)))
                :when (and (str/ends-with? (.getName f) suffix) (not (wanted (.getName f))))]
          (.delete f)))))
  nil)
