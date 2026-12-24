(ns hive-repl.config
  "Addon configuration: defaults, schema and merge."
  (:require [malli.core :as m]))

(def Config
  [:map
   [:repl/max-jvms [:int {:min 1}]]
   [:repl/heap [:string {:min 2}]]
   [:repl/min-free-mb [:int {:min 0}]]
   [:repl/idle-ms [:int {:min 1}]]
   [:repl/evict-grace-ms [:int {:min 0}]]
   [:repl/launch-timeout-ms [:int {:min 1}]]
   [:repl/eval-timeout-ms [:int {:min 1}]]
   [:repl/lease-ms [:int {:min 1}]]
   [:repl/tick-ms [:int {:min 0}]]
   [:repl/on-shutdown [:enum :stop :keep]]
   [:repl/cider [:enum :fallback :always :never]]
   [:repl/panel? :boolean]
   [:repl/feed-code? :boolean]
   [:repl/trace? :boolean]
   [:repl/trace-max [:int {:min 1}]]
   [:repl/trace-chars [:int {:min 1}]]
   [:repl/trace-files? :boolean]
   [:repl/trace-file-max [:int {:min 1}]]
   [:repl/export {:optional true} [:maybe [:map [:exporter/kind :keyword]]]]
   [:repl/export-code? :boolean]
   [:repl/events-max [:int {:min 1}]]
   [:repl/output-max [:int {:min 100}]]
   [:repl/forbidden-ports [:set :int]]
   [:repl/nrepl-version :string]
   [:repl/middleware [:sequential :string]]
   [:repl/extra-deps :map]
   [:repl/state-dir {:optional true} [:maybe :string]]])

(def defaults
  {:repl/max-jvms          4
   :repl/heap              "2g"
   :repl/min-free-mb       1024
   :repl/idle-ms           (* 45 60 1000)
   :repl/evict-grace-ms    (* 5 60 1000)
   :repl/launch-timeout-ms 180000
   :repl/eval-timeout-ms   600000
   :repl/lease-ms          300000
   ;; 0 disables the supervisor loop
   :repl/tick-ms           15000
   :repl/on-shutdown       :stop
   ;; :fallback serves `code cider` and the :default ICiderPort only while no
   ;; editor addon does; :always takes the port; :never leaves both alone
   :repl/cider             :fallback
   :repl/panel?            false
   :repl/feed-code?        false
   :repl/trace?            true
   :repl/trace-max         500
   ;; characters of code and output over all traced evals
   :repl/trace-chars       4000000
   :repl/trace-files?      true
   :repl/trace-file-max    2000000
   ;; where evals go as spans: a hive-ttracking.trace.export config, or nil
   :repl/export            nil
   :repl/export-code?      false
   :repl/events-max        500
   :repl/output-max        60000
   :repl/forbidden-ports   #{7910}
   :repl/nrepl-version     "1.8.0"
   :repl/middleware        []
   :repl/extra-deps        {}})

(defn- repl-keys [m]
  (into {} (filter (fn [[k _]] (and (keyword? k) (= "repl" (namespace k))))) m))

(defn build
  "Defaults overlaid by each of MAPS, whose :addon/config is read too. The
   host's port 7910 is always forbidden. Throws on an invalid value."
  [& maps]
  (let [config (-> (reduce (fn [acc m]
                             (merge acc (repl-keys (:addon/config m)) (repl-keys m)))
                           defaults maps)
                   (update :repl/forbidden-ports #(conj (set %) 7910)))]
    (when-not (m/validate Config config)
      (throw (ex-info "invalid hive-repl config"
                      {:problems (mapv (juxt :path :value) (:errors (m/explain Config config)))})))
    config))

(m/=> build [:=> [:cat [:* [:maybe :map]]] Config])
