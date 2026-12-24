(ns hive-repl.telemetry
  "What happened in the pool, as events: a bounded ring, local subscribers and
   the host's sinks. An event names agent, JVM, directory, duration and
   outcome; it carries code only when the config asks for it."
  (:require [hive-spi.resolve :as resolve]
            [hive-spi.swarm.ports.events :as host-events]
            [malli.core :as m]))

(def Event
  [:map
   [:type [:enum :jvm-starting :jvm-ready :jvm-failed :jvm-stopped :jvm-died :jvm-adopted
           :session-opened :session-closed :eval :lease-taken :lease-released
           :vitals]]
   [:vitals {:optional true} :map]
   [:at :int]
   [:agent {:optional true} [:maybe :string]]
   [:jvm {:optional true} [:maybe :string]]
   [:dir {:optional true} [:maybe :string]]
   [:session {:optional true} [:maybe :string]]
   [:ms {:optional true} [:maybe :int]]
   [:outcome {:optional true} [:maybe [:enum :ok :error :timeout :lost]]]
   [:reason {:optional true} [:maybe :string]]
   [:trace {:optional true} :string]            ; id of the eval in the trace
   [:code {:optional true} :string]])

(defn bus
  "An event bus keeping the last LIMIT events. SINKS are fns of one event."
  [limit sinks]
  {:ring (atom []) :limit limit :sinks (vec sinks) :subscribers (atom {})})

(defn publish!
  "Hand EVENT to every sink and subscriber without keeping it. Never throws."
  [{:keys [sinks subscribers]} event]
  (doseq [f (concat sinks (vals @subscribers))]
    (try (f event) (catch Throwable _isolated nil)))
  nil)

(defn emit!
  "Keep EVENT in the ring and publish it."
  [{:keys [ring limit] :as bus} event]
  (swap! ring (fn [xs] (let [xs (conj xs event) extra (- (count xs) limit)]
                         (if (pos? extra) (vec (drop extra xs)) xs))))
  (publish! bus event))

(defn recent
  "The last N events matching PRED, oldest first."
  ([bus n] (recent bus n (constantly true)))
  ([bus n pred] (vec (take-last n (filter pred @(:ring bus))))))

(defn subscribe! [bus key f] (swap! (:subscribers bus) assoc key f) key)
(defn unsubscribe! [bus key] (swap! (:subscribers bus) dissoc key) nil)

(defn metric
  "A timed EVENT as what hive-ttracking.metrics/record! takes: its key
   [:repl <type>], nanoseconds and :ok or :error. Nil for one without a
   duration. The key is a vector because readers select an area by its first
   element."
  [{:keys [type ms outcome]}]
  (when ms
    [[:repl type] (* 1000000 (long ms)) (if (contains? #{nil :ok} outcome) :ok :error)]))

(defn metrics-sink
  "Sends each timed event to the host's metrics sink (Prometheus and the
   `metrics` verbs read it)."
  [event]
  (when-let [args (metric event)]
    (when-let [record! (resolve/loaded-var 'hive-ttracking.metrics/record!)]
      (apply record! args))))

(defn backbone-sink
  "Publishes each event on the host's event backbone; silent with no host."
  [{:keys [type agent at] :as event}]
  (host-events/publish-event! (host-events/get-events)
                              {:type (keyword (str "repl-" (name type)))
                               :agent-id agent :timestamp at
                               :data (dissoc event :type :agent :at :code)}))

(def host-sinks [metrics-sink backbone-sink])

(m/=> recent [:function
              [:=> [:cat :map :int] [:vector Event]]
              [:=> [:cat :map :int ifn?] [:vector Event]]])
