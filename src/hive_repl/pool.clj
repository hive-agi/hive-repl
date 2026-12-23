(ns hive-repl.pool
  "Pure pool state and its decisions: which JVM serves a key, what may be
   evicted, who holds a lease. No clock, no process, no socket.

   A transition returns [pool' answer]."
  (:require [clojure.string :as str]
            [malli.core :as m]))

(def Key
  "What makes two requests able to share one JVM."
  [:map
   [:dir [:string {:min 1}]]
   [:aliases [:vector :string]]
   [:deps-hash :string]
   [:extras [:vector :string]]])

(def Lease
  [:map [:owner :string] [:until :int]])

(def Jvm
  [:map
   [:id [:string {:min 1}]]
   [:dir :string]
   [:status [:enum :starting :ready :stopping]]
   [:owned? :boolean]
   [:last-used-at :int]
   [:key {:optional true} [:maybe Key]]
   [:port {:optional true} [:maybe :int]]
   [:pid {:optional true} [:maybe :int]]
   [:proc-start {:optional true} [:maybe :int]]
   [:lease {:optional true} [:maybe Lease]]
   [:running {:optional true} [:map-of :string :map]]])

(def Session
  [:map
   [:name [:string {:min 1}]]
   [:jvm :string]
   [:agent :string]
   [:wire-id :string]
   [:opened-at :int]
   [:last-used-at :int]
   [:evals :int]])

(def Pool
  [:map
   [:jvms [:map-of :string Jvm]]
   [:sessions [:map-of :string Session]]])

(def empty-pool {:jvms {} :sessions {}})

;; -----------------------------------------------------------------------------
;; Queries
;; -----------------------------------------------------------------------------

(defn jvm [pool id] (get-in pool [:jvms id]))
(defn session [pool nm] (get-in pool [:sessions nm]))

(defn sessions-of
  "Sessions open on JVM ID, by name."
  [pool id]
  (sort-by :name (filter #(= id (:jvm %)) (vals (:sessions pool)))))

(defn jvm-for-key [pool key]
  (first (filter #(and (= key (:key %)) (not= :stopping (:status %))) (vals (:jvms pool)))))

(defn jvm-on-port [pool port]
  (first (filter #(and (= port (:port %)) (not= :stopping (:status %))) (vals (:jvms pool)))))

(defn session-for
  "AGENT's session on JVM ID, or nil."
  [pool agent id]
  (first (filter #(= agent (:agent %)) (sessions-of pool id))))

(defn lease-holder
  "The owner of a lease on JVM J that is in force at NOW, or nil."
  [j now]
  (let [{:keys [owner until]} (:lease j)]
    (when (and owner (< now until)) owner)))

(defn busy? [j now]
  (boolean (or (seq (:running j)) (lease-holder j now))))

(defn evictable
  "Ids of the JVMs that may be stopped for room, least recently used first:
   ours, ready, not busy, and either without sessions or unused for GRACE-MS."
  [pool now grace-ms]
  (->> (vals (:jvms pool))
       (filter #(and (:owned? %) (= :ready (:status %)) (not (busy? % now))
                     (or (empty? (sessions-of pool (:id %)))
                         (<= grace-ms (- now (:last-used-at %))))))
       (sort-by (juxt :last-used-at :id))
       (mapv :id)))

(defn idle
  "Ids of our ready JVMs that nobody used for IDLE-MS and that are not busy."
  [pool now idle-ms]
  (->> (vals (:jvms pool))
       (filter #(and (:owned? %) (= :ready (:status %)) (not (busy? % now))
                     (<= idle-ms (- now (:last-used-at %)))))
       (map :id) sort vec))

;; -----------------------------------------------------------------------------
;; Transitions
;; -----------------------------------------------------------------------------

(defn admit
  "Find or reserve the JVM for CANDIDATE's :key. The answer is
     {:decision :reuse  :id id}
     {:decision :spawn  :id id :evict id-or-nil}   CANDIDATE is reserved
     {:decision :refuse :jvms [..]}                no room and nothing evictable
   An evicted JVM is marked :stopping."
  [pool candidate {:keys [max-jvms grace-ms]} now]
  (if-let [hit (jvm-for-key pool (:key candidate))]
    [(assoc-in pool [:jvms (:id hit) :last-used-at] now) {:decision :reuse :id (:id hit)}]
    (let [live    (filter #(and (:owned? %) (not= :stopping (:status %))) (vals (:jvms pool)))
          full?   (<= max-jvms (count live))
          evict   (when full? (first (evictable pool now grace-ms)))]
      (if (and full? (nil? evict))
        [pool {:decision :refuse :jvms (vec (sort (map :id live)))}]
        [(cond-> (assoc-in pool [:jvms (:id candidate)] (assoc candidate :status :starting :last-used-at now))
           evict (assoc-in [:jvms evict :status] :stopping))
         {:decision :spawn :id (:id candidate) :evict evict}]))))

(defn retire-idle
  "Mark the JVMs `idle` names :stopping. Answers them."
  [pool now idle-ms]
  (let [ids (idle pool now idle-ms)]
    [(reduce #(assoc-in %1 [:jvms %2 :status] :stopping) pool ids)
     (mapv #(jvm pool %) ids)]))

(defn put-jvm [pool j] (assoc-in pool [:jvms (:id j)] j))

(defn drop-jvm
  "POOL without JVM ID and its sessions."
  [pool id]
  (-> pool
      (update :jvms dissoc id)
      (update :sessions #(into {} (remove (fn [[_ s]] (= id (:jvm s)))) %))))

(defn put-session
  "Add session S unless its name is taken by another JVM or agent. Answers
   {:ok? bool :taken-by Session?}."
  [pool s]
  (let [other (session pool (:name s))]
    (cond
      (nil? (jvm pool (:jvm s))) [pool {:ok? false}]
      other                      [pool {:ok? false :taken-by other}]
      :else                      [(assoc-in pool [:sessions (:name s)] s) {:ok? true}])))

(defn drop-session [pool nm] (update pool :sessions dissoc nm))

(defn begin-eval
  "Register eval E {:id :agent :session?} on JVM ID. Answers {:ok? true}, or
   {:ok? false} with :blocked-by (another agent's lease), :session-busy? true
   (the session still runs an eval) or :gone? true."
  [pool id {:keys [agent session] eval-id :id :as e} now]
  (let [j      (jvm pool id)
        holder (lease-holder j now)]
    (cond
      (or (nil? j) (not= :ready (:status j))) [pool {:ok? false :gone? true}]
      (and holder (not= holder agent))        [pool {:ok? false :blocked-by holder}]
      (and session (some #(= session (:session %)) (vals (:running j))))
      [pool {:ok? false :session-busy? true}]
      :else
      [(cond-> (-> pool
                   (assoc-in [:jvms id :running eval-id] e)
                   (assoc-in [:jvms id :last-used-at] now))
         (get-in pool [:sessions session])
         (update-in [:sessions session] #(-> % (assoc :last-used-at now) (update :evals inc))))
       {:ok? true}])))

(defn end-eval
  "Drop eval EVAL-ID from JVM ID; POOL itself when it does not run there."
  [pool id eval-id now]
  (if (get-in pool [:jvms id :running eval-id])
    (-> pool
        (update-in [:jvms id :running] dissoc eval-id)
        (assoc-in [:jvms id :last-used-at] now))
    pool))

(defn others-running
  "Agents other than AGENT with an eval in flight on JVM ID."
  [pool id agent]
  (->> (vals (:running (jvm pool id))) (map :agent) (remove #{agent}) distinct sort vec))

(defn take-lease
  "Lease JVM ID to AGENT until NOW + TTL-MS. A lease AGENT holds is renewed and
   never shortened."
  [pool id agent now ttl-ms]
  (let [j        (jvm pool id)
        holder   (lease-holder j now)
        renewed? (= holder agent)
        until    (cond-> (+ now ttl-ms) renewed? (max (:until (:lease j))))]
    (cond
      (nil? j)                   [pool {:ok? false :gone? true}]
      (and holder (not renewed?)) [pool {:ok? false :blocked-by holder}]
      :else [(assoc-in pool [:jvms id :lease] {:owner agent :until until})
             {:ok? true :until until :renewed? renewed?}])))

(defn release-lease
  "Drop AGENT's lease on JVM ID. Answers {:released? bool}."
  [pool id agent]
  (if (= agent (get-in pool [:jvms id :lease :owner]))
    [(update-in pool [:jvms id] dissoc :lease) {:released? true}]
    [pool {:released? false}]))

(defn release-agent
  "Drop every session and lease of AGENT. Answers the dropped sessions."
  [pool agent]
  (let [gone (filterv #(= agent (:agent %)) (vals (:sessions pool)))]
    [(reduce (fn [p id] (first (release-lease p id agent)))
             (update pool :sessions #(apply dissoc % (map :name gone)))
             (keys (:jvms pool)))
     gone]))

(defn agents
  "Every agent holding a session or a lease."
  [pool]
  (into (sorted-set)
        (concat (map :agent (vals (:sessions pool)))
                (keep #(get-in % [:lease :owner]) (vals (:jvms pool))))))

(defn default-session-name
  "A free session name for AGENT on JVM J."
  [pool agent j]
  (let [dir  (:dir j)
        base (str agent "@" (subs dir (inc (or (str/last-index-of dir "/") -1))))]
    (->> (cons base (map #(str base "-" %) (iterate inc 2)))
         (remove #(session pool %))
         first)))

(m/=> evictable [:=> [:cat Pool :int :int] [:vector :string]])
(m/=> idle [:=> [:cat Pool :int :int] [:vector :string]])
(m/=> admit [:=> [:cat Pool :map [:map [:max-jvms :int] [:grace-ms :int]] :int]
             [:tuple Pool [:map [:decision [:enum :reuse :spawn :refuse]]]]])
(m/=> put-session [:=> [:cat Pool Session] [:tuple Pool [:map [:ok? :boolean]]]])
(m/=> begin-eval [:=> [:cat Pool :string [:map [:id :string] [:agent :string]] :int]
                  [:tuple Pool [:map [:ok? :boolean]]]])
(m/=> take-lease [:=> [:cat Pool :string :string :int :int] [:tuple Pool [:map [:ok? :boolean]]]])
(m/=> release-lease [:=> [:cat Pool :string :string] [:tuple Pool [:map [:released? :boolean]]]])
(m/=> release-agent [:=> [:cat Pool :string] [:tuple Pool [:vector Session]]])
(m/=> default-session-name [:=> [:cat Pool :string Jvm] :string])
