(ns hive-repl.procfs
  "Reading /proc. Off Linux every answer is nil."
  (:require [clojure.string :as str])
  (:import (java.nio.file Files Path)))

(defn text
  "The content of PATH, or nil when it cannot be read. Read in one piece: a
   stream asks a /proc file for its available bytes, which some kernels
   refuse."
  [path]
  (try (String. (Files/readAllBytes (Path/of (str path) (into-array String []))))
       (catch java.io.IOException _absent-or-ended nil)))

(defn kb-line-mb
  "The MB value of the line of TEXT that starts with KEY, or nil."
  [text key]
  (some (fn [line]
          (when (str/starts-with? line key)
            (some-> (apply str (filter #(Character/isDigit (char %)) line))
                    parse-long (quot 1024))))
        (str/split-lines (str text))))
