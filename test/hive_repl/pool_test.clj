(ns hive-repl.pool-test
  (:require [clojure.test :refer [deftest is testing]]
            [clojure.test.check.clojure-test :refer [defspec]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [hive-repl.pool :as pool]
            [malli.core :as m]))

(defn- key-of [dir] {:dir dir :aliases [] :deps-hash "h" :extras []})

(defn- candidate [id dir]
  {:id id :key (key-of dir) :dir dir :owned? true :status :starting :last-used-at 0})

(def limits {:max-jvms 2 :grace-ms 100})

(defn- with-ready [p id dir now]
  (let [[p' a] (pool/admit p (candidate id dir) limits now)]
    (cond-> p' (= :spawn (:decision a)) (assoc-in [:jvms (:id a) :status] :ready))))

(defn- session [nm id agent]
  {:name nm :jvm id :agent agent :wire-id "w" :opened-at 0 :last-used-at 0 :evals 0})

(deftest one-jvm-per-key
  (let [p (with-ready pool/empty-pool "a" "/x" 0)]
    (is (= {:decision :reuse :id "a"} (second (pool/admit p (candidate "b" "/x") limits 1))))
    (is (= :spawn (:decision (second (pool/admit p (candidate "b" "/y") limits 1)))))
    (is (= :spawn (:decision (second (pool/admit p (assoc-in (candidate "b" "/x") [:key :deps-hash] "new")
                                                 limits 1))))
        "changed deps files ask for another JVM")))

(deftest a-full-pool-evicts-only-what-nobody-needs
  (let [p (-> pool/empty-pool (with-ready "a" "/a" 0) (with-ready "b" "/b" 10))]
    (testing "least recently used goes first"
      (let [[p' a] (pool/admit p (candidate "c" "/c") limits 20)]
        (is (= "a" (:evict a)))
        (is (= :stopping (get-in p' [:jvms "a" :status])))))
    (testing "a JVM with a session needs the grace period"
      (let [p (-> p (pool/put-session (session "s1" "a" "x")) first
                  (pool/put-session (session "s2" "b" "y")) first)]
        (is (= :refuse (:decision (second (pool/admit p (candidate "c" "/c") limits 20)))))
        (is (= "a" (:evict (second (pool/admit p (candidate "c" "/c") limits 105)))))))
    (testing "a busy or leased JVM stays"
      (let [p (-> p (pool/begin-eval "a" {:id "e" :agent "x"} 20) first
                  (pool/take-lease "b" "y" 20 1000) first)]
        (is (= :refuse (:decision (second (pool/admit p (candidate "c" "/c") limits 500)))))))))

(deftest a-lease-keeps-others-out-until-it-ends
  (let [p (with-ready pool/empty-pool "a" "/a" 0)
        [p _] (pool/take-lease p "a" "x" 0 100)]
    (is (= {:ok? false :blocked-by "x"} (second (pool/begin-eval p "a" {:id "e" :agent "y"} 50))))
    (is (:ok? (second (pool/begin-eval p "a" {:id "e" :agent "x"} 50))))
    (is (:ok? (second (pool/begin-eval p "a" {:id "e" :agent "y"} 100))) "expired")
    (is (= 100 (:until (second (pool/take-lease p "a" "x" 10 20)))) "a renewal never shortens")
    (is (= {:released? false} (second (pool/release-lease p "a" "y"))))
    (is (= {:released? true} (second (pool/release-lease p "a" "x"))))))

(deftest one-eval-per-session
  (let [p (with-ready pool/empty-pool "a" "/a" 0)
        [p _] (pool/begin-eval p "a" {:id "e1" :agent "x" :session "s"} 0)]
    (is (:session-busy? (second (pool/begin-eval p "a" {:id "e2" :agent "x" :session "s"} 0))))
    (is (:ok? (second (pool/begin-eval p "a" {:id "e2" :agent "x" :session "t"} 0))))
    (is (:ok? (second (pool/begin-eval (pool/end-eval p "a" "e1" 1) "a"
                                       {:id "e2" :agent "x" :session "s"} 1))))))

(deftest releasing-an-agent-leaves-the-others
  (let [p (-> (with-ready pool/empty-pool "a" "/a" 0)
              (pool/put-session (session "s1" "a" "x")) first
              (pool/put-session (session "s2" "a" "y")) first
              (pool/take-lease "a" "x" 0 100) first)
        [p' gone] (pool/release-agent p "x")]
    (is (= ["s1"] (map :name gone)))
    (is (= ["s2"] (map :name (pool/sessions-of p' "a"))))
    (is (nil? (get-in p' [:jvms "a" :lease])))
    (is (= #{"y"} (pool/agents p')))))

(deftest session-names
  (let [p (-> (with-ready pool/empty-pool "a" "/w/proj" 0)
              (pool/put-session (session "x@proj" "a" "x")) first)]
    (is (= "x@proj-2" (pool/default-session-name p "x" (pool/jvm p "a"))))
    (is (= "x" (-> (pool/put-session p (session "x@proj" "a" "z")) second :taken-by :agent)))))

;; -----------------------------------------------------------------------------
;; Properties over random histories
;; -----------------------------------------------------------------------------

(def gen-step
  (let [agent (gen/elements ["x" "y" "z"]) id (gen/elements ["j0" "j1" "j2" "j3" "j4"])]
    (gen/one-of
     [(gen/tuple (gen/return :admit) id (gen/elements ["/a" "/b" "/c" "/d"]))
      (gen/tuple (gen/return :begin) id agent)
      (gen/tuple (gen/return :end) id agent)
      (gen/tuple (gen/return :lease) id agent)
      (gen/tuple (gen/return :session) id agent)
      (gen/tuple (gen/return :leave) id agent)])))

(defn- step [[p evicted-busy?] [now [op id who]]]
  (case op
    :admit (if (pool/jvm p id)
             [p evicted-busy?]
             (let [[p' {:keys [decision evict]}] (pool/admit p (candidate id who) limits now)]
               [(cond-> p'
                  evict (pool/drop-jvm evict)
                  (= :spawn decision) (assoc-in [:jvms id :status] :ready))
                (or evicted-busy? (boolean (and evict (pool/busy? (pool/jvm p evict) now))))]))
    :begin [(first (pool/begin-eval p id {:id (str id who) :agent who} now)) evicted-busy?]
    :end [(pool/end-eval p id (str id who) now) evicted-busy?]
    :lease [(first (pool/take-lease p id who now 5)) evicted-busy?]
    :session [(first (pool/put-session p (session (str who "@" id) id who))) evicted-busy?]
    :leave [(first (pool/release-agent p who)) evicted-busy?]))

(defspec histories-keep-the-pool-sound 200
  (prop/for-all [steps (gen/vector gen-step 0 60)]
                (let [[p evicted-busy?] (reduce step [pool/empty-pool false] (map-indexed vector steps))
                      jvms (vals (:jvms p))]
                  (and (m/validate pool/Pool p)
                       (not evicted-busy?)
                       (<= (count jvms) (:max-jvms limits))
                       (or (empty? jvms) (apply distinct? (map :key jvms)))
                       (every? #(contains? (:jvms p) (:jvm %)) (vals (:sessions p)))))))
