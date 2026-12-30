(ns hive-repl.machine-test
  "The adapters that need no pooled JVM: command line, files, /proc, responses."
  (:require [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [hive-repl.config :as config]
            [hive-repl.host :as host]
            [hive-repl.jvms :as jvms]
            [hive-repl.ports :as ports]
            [hive-repl.process :as process]
            [hive-repl.procfs :as procfs]
            [hive-repl.remote :as remote])
  (:import (java.net ServerSocket)
           (java.nio.file Files)
           (java.nio.file.attribute FileAttribute)))

(defn temp-dir []
  (str (.toRealPath (Files/createTempDirectory "hive-repl" (make-array FileAttribute 0))
                    (make-array java.nio.file.LinkOption 0))))

(deftest the-command-line
  (let [deps (process/sdeps {:deps {'a/b {:local/root "../b"}}} (config/build {:repl/extra-deps {'c/d {:mvn/version "1"}}
                                             :repl/middleware ["my.mw/wrap"]})
                            42)
        argv (process/argv {:id "x" :heap "1g" :aliases ["dev" "test"] :extras ["-J-Da=b"]} deps)]
    (is (= "clojure" (first argv)))
    (is (every? (set argv) ["-J-Xmx1g" "-J-Dhive.repl.id=x" "-J-Da=b"]))
    (is (= "-M:dev:test:hive-repl/server" (last argv)))
    (is (= deps (edn/read-string (nth argv (inc (.indexOf ^java.util.List argv "-Sdeps"))))))
    (is (= #{'a/b 'c/d 'nrepl/nrepl} (set (keys (:deps deps)))))
    (let [[flag form] (get-in deps [:aliases :hive-repl/server :main-opts])]
      (is (= "-e" flag))
      (is (= 'do (first (read-string form))))
      (is (str/includes? form "\"127.0.0.1\"")))))

(deftest an-alias-heap-above-the-cap-is-lowered
  (let [opts ["-Xmx6g" "-Xms2g" "-XX:SoftMaxHeapSize=4g"]
        soft "-J-XX:SoftMaxHeapSize="]
    (is (= ["-J-Xms1500m" (str soft "1500m")] (process/lowered-heap "1500m" opts [])))
    (is (= [(str soft "2g")] (process/lowered-heap "2g" opts [])) "an equal -Xms may stay")
    (is (= ["-J-Xms1g" (str soft "1g")] (process/lowered-heap "8g" opts ["-J-Xmx1g"])) "the caller's -Xmx is the cap")
    (is (= [(str soft "1g")] (process/lowered-heap "1g" opts ["-J-Xms64m"])) "what the caller sets is kept")
    (is (= [] (process/lowered-heap "8g" opts []) (process/lowered-heap "1g" ["-Xmx6g"] []))))
  (testing "the options come from the selected aliases, the later map first"
    (is (= ["-Xms2g"] (process/alias-opts ["dev"] {:aliases {:dev {:jvm-opts ["-Xms2g"]} :x {:jvm-opts ["-Xms9g"]}}} nil)))
    (is (= ["-Xms1g"] (process/alias-opts ["dev"] {:aliases {:dev {:jvm-opts ["-Xms2g"]}}} {:aliases {:dev {:jvm-opts ["-Xms1g"]}}}))))
  (let [argv (process/argv {:id "x" :heap "1g" :aliases ["dev"] :alias-opts ["-Xms2g"] :extras []} {})]
    (is (some #{"-J-Xms1g"} argv))))

(deftest the-ready-line
  (is (= {:port 1 :pid 2} (process/parse-ready "Downloading\nhive-repl-ready {:port 1, :pid 2}\nmore")))
  (is (nil? (process/parse-ready "hive-repl-ready {:port")))
  (is (nil? (process/parse-ready ""))))

(deftest a-process-we-did-not-start-is-never-signalled
  (let [p (.start (ProcessBuilder. ^java.util.List ["sleep" "60"]))
        l (process/launcher config/defaults (temp-dir))
        started (-> p .toHandle .info .startInstant .get .toEpochMilli)]
    (try
      (doseq [proof [{} {:proc-start started} {:proc-start 1}]]
        (let [j (merge {:id "x" :pid (.pid p)} proof)]
          (is (not= :ours (ports/standing l j)))
          (ports/stop! l j)
          (is (.isAlive p))))
      (is (= :unproven (ports/standing l {:id "x" :pid (.pid p) :proc-start started})))
      (finally (.destroyForcibly p)))))

(deftest port-files
  (let [h (host/machine) d (temp-dir) f (io/file d ".nrepl-port")]
    (with-open [live (ServerSocket. 0)]
      (spit f (str (.getLocalPort live)))
      (is (nil? (ports/publish-port! h d 1)) "a live server keeps its file")
      (is (= (str (.getLocalPort live)) (slurp f))))
    (is (ports/publish-port! h d 45678) "a dead one is replaced")
    (ports/retract-port! h d 1)
    (is (.exists f))
    (ports/retract-port! h d 45678)
    (is (not (.exists f)))))

(deftest project-directories
  (let [h (host/machine) d (temp-dir)]
    (spit (io/file d "deps.edn") "{:aliases {:dev {} :x/y {}}}")
    (.mkdirs (io/file d "src/a"))
    (.mkdirs (io/file d "sub/.git"))
    (is (= d (ports/project-root h (str d "/src/a"))))
    (is (= (str d "/sub") (ports/project-root h (str d "/sub"))) "stays inside its own repository")
    (is (nil? (ports/project-root h (str d "/missing"))))
    (let [before (ports/project-deps h d)]
      (is (= #{"dev" "x/y"} (:aliases before)))
      (spit (io/file d "local.deps.edn") "{}")
      (is (not= (:hash before) (:hash (ports/project-deps h d)))))))

(deftest the-ledger-has-one-owner
  (let [d (temp-dir) a (host/ledger d)]
    (ports/save-jvms! a [{:id "a" :port 1 :status :ready}])
    (let [b (host/ledger d)]
      (is (= [] (ports/load-jvms b)) "a second host sees nothing of the first")
      (ports/save-jvms! b [{:id "b" :port 2}])
      (ports/release! b))
    (ports/release! a)
    (let [c (host/ledger d)]
      (is (= [{:id "a" :port 1} {:id "b" :port 2}] (ports/load-jvms c))
          "the next owner gets both")
      (ports/release! c))))

(deftest procfs-reading
  (is (= 2 (procfs/kb-line-mb "A: 1 kB\nMemAvailable:   2048 kB" "MemAvailable:")))
  (is (nil? (procfs/kb-line-mb nil "x")))
  (is (nil? (procfs/text "/no/such/file"))))

(deftest reading-responses
  (is (= {:ok? true :out "hi\n" :err "" :values ["1" "2"] :ns "b" :ex nil}
         (remote/answer [{:out "hi\n"} {:value "1" :ns "a"} {:value "2" :ns "b"} {:status ["done"]}] 100)))
  (is (= "interrupted" (:ex (remote/answer [{:status ["done" "interrupted"]}] 100))))
  (is (str/includes? (:out (remote/answer [{:out (apply str (repeat 50 "x"))}] 10)) "40 more characters cut"))
  (is (= "hi\n=> 1" (remote/render {:out "hi\n" :err "" :values ["1"] :ex nil})))
  (is (= "=> nil" (remote/render {:out "" :err "" :values [] :ex nil})))
  (is (= 50 (remote/cpu-pct {:uptime-ms 0 :cpu-ms 0} {:uptime-ms 1000 :cpu-ms 500})))
  (is (nil? (remote/cpu-pct nil {:uptime-ms 1000 :cpu-ms 500}))))

(deftest alias-spellings
  (doseq [x [["dev" "test"] [:dev :test] ":dev:test" "dev, test" ":dev :test"]]
    (is (= ["dev" "test"] (jvms/alias-names x))))
  (is (= [] (jvms/alias-names nil)))
  (is (= ["a/b"] (jvms/alias-names [:a/b]))))

(deftest config-is-checked
  (is (contains? (:repl/forbidden-ports (config/build {:repl/forbidden-ports #{}})) 7910))
  (is (= "1g" (:repl/heap (config/build {:addon/config {:repl/heap "1g"} :other 1}))))
  (is (thrown? clojure.lang.ExceptionInfo (config/build {:repl/cider :maybe}))))
