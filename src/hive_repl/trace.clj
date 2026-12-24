(ns hive-repl.trace
  "What was evaluated and what came back, as plain data.

   An eval is told as events: :started, one :part for each piece of output as
   it arrives, :ended. The store folds them into entries and hands each event
   to its subscribers. Text, files, panels and JSON are projections of this
   data and live elsewhere."
  (:require [clojure.string :as str]
            [hive-repl.mask :as mask]
            [hive-repl.telemetry :as telemetry]
            [hive-ttracking.trace.context :as ctx]
            [malli.core :as m]))

(def Part
  "One piece of what came back. :out and :err are raw output, :value is one
   form's printed value, :ex names an exception."
  [:map
   [:kind [:enum :out :err :value :ex]]
   [:text :string]])

(def Entry
  "One eval. It runs until it has an :outcome."
  [:map
   [:id :string]
   [:seq :int]                                  ; order of start
   [:rev :int]                                  ; last change; what a cursor compares
   [:kind [:enum :eval :load-file :tool]]
   [:agent [:maybe :string]]
   [:session [:maybe :string]]                  ; nil for a temporary session
   [:jvm [:maybe :string]]
   [:dir [:maybe :string]]
   [:ns :string]                                ; the namespace it started in
   [:code :string]
   [:parts [:vector Part]]
   [:chars :int]                                ; output kept
   [:cut :int]                                  ; characters not kept
   [:started-at :int]
   [:ended-at {:optional true} :int]
   [:ms {:optional true} :int]
   [:outcome {:optional true} [:enum :ok :error :timeout :lost]]
   [:reason {:optional true} [:maybe :string]]
   [:parent {:optional true} ctx/Context]])     ; the caller's span

(def Event
  "What a subscriber gets: ENTRY as it is after the event. A :part also carries
   the new PART, and :fresh?, true when it begins on a new line."
  [:map
   [:event [:enum :started :part :ended]]
   [:entry Entry]
   [:part {:optional true} Part]
   [:fresh? {:optional true} :boolean]])

;; -----------------------------------------------------------------------------
;; Text kept
;; -----------------------------------------------------------------------------

(defn- keep-chars
  "[kept cut]: the first ROOM characters of S, masked, and how many it lost."
  [s room]
  (let [n (count s) k (max 0 (min room n))]
    [(mask/mask (subs s 0 k)) (- n k)]))

(def ^:private chunk-chars
  "Output is joined to the last part of its kind while that is shorter."
  2048)

(defn- output? [kind] (contains? #{:out :err} kind))

(defn fresh-line?
  "True when what follows PARTS begins on a new line."
  [parts]
  (let [{:keys [kind text]} (peek parts)]
    (or (not (output? kind)) (str/ends-with? text "\n"))))

(defn- join-part [parts {:keys [kind text] :as part}]
  (let [{last-kind :kind last-text :text} (peek parts)]
    (if (and (output? kind) (= kind last-kind) (< (count last-text) chunk-chars))
      (conj (pop parts) {:kind kind :text (str last-text text)})
      (conj parts part))))

;; -----------------------------------------------------------------------------
;; The fold: (limits state & args) -> [state' event], or nil for no change
;; -----------------------------------------------------------------------------

(def empty-state
  {:tick 0 :chars 0 :entries (sorted-map) :seq-of {} :ns-of {}})

(defn- weight [{:keys [code parts]}]
  (transduce (map (comp count :text)) + (count code) parts))

(defn- drop-entry [state {:keys [id seq] :as entry}]
  (-> state
      (update :entries dissoc seq)
      (update :seq-of dissoc id)
      (update :chars - (weight entry))))

(defn- trim
  "Without the oldest ended entries while STATE is over a limit."
  [{:keys [max-entries max-chars] :as limits} {:keys [entries chars] :as state}]
  (if-let [oldest (when (or (< max-entries (count entries)) (< max-chars chars))
                    (first (filter :outcome (vals entries))))]
    (recur limits (drop-entry state oldest))
    state))

(defn- put-entry
  "STATE with ENTRY, which GREW by that many characters."
  [limits state entry grew event]
  (let [tick  (inc (:tick state))
        entry (assoc entry :rev tick)]
    [(trim limits (-> state
                      (assoc :tick tick)
                      (assoc-in [:entries (:seq entry)] entry)
                      (assoc-in [:seq-of (:id entry)] (:seq entry))
                      (update :chars + grew)))
     (assoc event :entry entry)]))

(defn- entry-of [state id] (get-in state [:entries (get-in state [:seq-of id])]))

(defn begin
  "WHAT started: :id :code :at, and the :kind :agent :session :jvm :dir :ns
   :parent that are known."
  [{:keys [entry-chars] :as limits} state {:keys [code at ns session] :as what}]
  (let [[code cut] (keep-chars code entry-chars)]
    (put-entry limits state
               (merge {:kind :eval :agent nil :session nil :jvm nil :dir nil}
                      (select-keys what [:id :kind :agent :session :jvm :dir :parent])
                      {:seq (inc (:tick state)) :parts [] :chars 0 :cut cut :code code :started-at at
                       :ns  (or ns (get-in state [:ns-of session]) "user")})
               (count code)
               {:event :started})))

(defn add-part
  "PART arrived for eval ID. All output of one eval shares :entry-chars; a value
   has as much of its own, so a loud eval still shows its result."
  [{:keys [entry-chars] :as limits} state id {:keys [kind text]}]
  (let [{:keys [parts chars] :as entry} (entry-of state id)]
    (when (and entry (seq text))
      (let [[kept cut] (keep-chars text (if (output? kind) (- entry-chars chars) entry-chars))
            part       {:kind kind :text kept}]
        (put-entry limits state
                   (cond-> (update entry :cut + cut)
                     (seq kept)     (assoc :parts (join-part parts part))
                     (output? kind) (update :chars + (count kept)))
                   (count kept)
                   {:event :part :part part :fresh? (fresh-line? parts)})))))

(defn end
  "Eval ID ended: :at :outcome, a :reason, and the :ns its session is in now."
  [limits state id {:keys [at outcome reason ns]}]
  (when-let [{:keys [session started-at] :as entry} (entry-of state id)]
    (put-entry limits (cond-> state (and session ns) (assoc-in [:ns-of session] ns))
               (cond-> (assoc entry :ended-at at :ms (- at started-at) :outcome outcome)
                 reason (assoc :reason reason))
               0
               {:event :ended})))

;; -----------------------------------------------------------------------------
;; Store. Every fn below takes nil for a store that is switched off.
;; -----------------------------------------------------------------------------

(defn store
  "An empty store. LIMITS :max-entries, :max-chars over all entries, and
   :entry-chars of output per eval."
  [limits]
  {:limits limits :state (atom empty-state) :bus (telemetry/bus 0 [])})

(defn from-config [config]
  (when (:repl/trace? config)
    (store {:max-entries (:repl/trace-max config)
            :max-chars   (:repl/trace-chars config)
            :entry-chars (:repl/output-max config)})))

(defn- tell! [{:keys [state bus limits]} step & args]
  (let [event (volatile! nil)]
    (swap! state (fn [s]
                   (let [[s' e] (apply step limits s args)]
                     (vreset! event e)
                     (or s' s))))
    (when-let [e @event] (telemetry/publish! bus e))
    nil))

(defn begin! [store what] (when store (tell! store begin what)))
(defn part! [store id part] (when store (tell! store add-part id part)))
(defn end! [store id how] (when store (tell! store end id how)))

(defn retain-sessions!
  "Forget which namespace a session was in, for all but the sessions that the fn
   NAMES answers. The entries stay."
  [store names]
  (when store (swap! (:state store) update :ns-of #(select-keys % (names))))
  nil)

(defn subscribe!
  "Call F with every Event, on the thread of the eval, until KEY unsubscribes."
  [store key f]
  (when store (telemetry/subscribe! (:bus store) key f)))

(defn unsubscribe! [store key] (when store (telemetry/unsubscribe! (:bus store) key)))

;; -----------------------------------------------------------------------------
;; Queries
;; -----------------------------------------------------------------------------

(def default-limit 20)

(def Query
  [:map
   [:id {:optional true} :string]
   [:session {:optional true} :string]
   [:agent {:optional true} :string]
   [:jvm {:optional true} :string]
   [:dir {:optional true} :string]
   [:text {:optional true} :string]
   [:failed? {:optional true} :boolean]
   [:since {:optional true} :int]
   [:limit {:optional true} [:int {:min 1}]]])

(defn- mentions? [{:keys [code parts]} text]
  (let [text (str/lower-case text)]
    (boolean (some #(str/includes? (str/lower-case %) text) (cons code (map :text parts))))))

(defn- matcher [{:keys [text failed?] :as query}]
  (let [same (select-keys query [:id :session :agent :jvm :dir])]
    (fn [entry]
      (and (= same (select-keys entry (keys same)))
           (or (not failed?) (contains? #{:error :timeout :lost} (:outcome entry)))
           (or (nil? text) (mentions? entry text))))))

(defn select
  "The entries QUERY asks for, in order of start: the newest :limit, or with
   :since the first :limit that changed after that cursor. {:cursor :total
   :entries}; pass :cursor as :since to read on. An eval that still ran is
   answered again once it changed."
  [store {:keys [since limit] :or {limit default-limit} :as query}]
  (let [{:keys [tick entries]} (if store @(:state store) empty-state)
        hits (filterv (matcher query) (vals entries))
        page (if since
               (take limit (sort-by :rev (filter #(< since (:rev %)) hits)))
               (take-last limit hits))]
    {:cursor  (if since (reduce max since (map :rev page)) tick)
     :total   (count hits)
     :entries (vec (sort-by :seq page))}))

(defn brief
  "ENTRY with at most N characters of its code and of each part."
  [{:keys [id] :as entry} n]
  (let [clip (fn [s]
               (let [more (- (count s) n)]
                 (if (pos? more)
                   (str (subs s 0 n) "\n[" more " more characters: repl log id=" id "]")
                   s)))]
    (-> entry
        (update :code clip)
        (update :parts (partial mapv #(update % :text clip))))))

(m/=> select [:=> [:cat [:maybe :map] Query]
              [:map [:cursor :int] [:total :int] [:entries [:vector Entry]]]])
