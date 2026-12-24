(ns hive-repl.wire
  "IWire over nREPL's bencode transport. One socket per JVM; a reader thread
   routes each response to the request whose :id it carries, so evals in
   different nREPL sessions run at the same time on one connection."
  (:require [clojure.walk :as walk]
            [hive-dsl.result :as r]
            [hive-repl.ports :as ports]
            [nrepl.transport :as transport])
  (:import (java.net InetSocketAddress Socket)
           (java.util.concurrent LinkedBlockingQueue TimeUnit)))

(def connect-timeout-ms 5000)

(def interrupt-grace-ms
  "How long an interrupted eval may take to answer."
  3000)

(defn status? [msg s]
  (boolean (some #(= s (name %)) (:status msg))))

(defn- fail-pending!
  "Mark CONN closed and wake every waiting request."
  [{:keys [closed? pending]}]
  (reset! closed? true)
  (doseq [^LinkedBlockingQueue q (vals @pending)] (.offer q ::closed)))

(defn- read-loop! [{:keys [transport pending closed?] :as conn}]
  (try
    (while (not @closed?)
      (when-let [msg (transport/recv transport)]
        (when-let [^LinkedBlockingQueue q (get @pending (:id msg))]
          (.offer q (walk/keywordize-keys msg)))))
    (catch Throwable _connection-ended nil)
    (finally (fail-pending! conn))))

(defn- collect!
  "Responses from Q until done, closed or DEADLINE, each shown to ON-MESSAGE."
  [^LinkedBlockingQueue q acc deadline on-message]
  (loop [acc acc]
    (let [left (- deadline (System/currentTimeMillis))
          msg  (when (pos? left) (.poll q left TimeUnit/MILLISECONDS))]
      (when (and on-message (map? msg))
        (try (on-message msg) (catch Exception _listener-failed nil)))
      (cond
        (nil? msg)           {:responses acc :done? false}
        (= ::closed msg)     {:responses acc :done? false :closed? true}
        (status? msg "done") {:responses (conj acc msg) :done? true}
        :else                (recur (conj acc msg))))))

(defn- lost [{:keys [port]} why]
  (r/err :repl/connection-lost {:message (str "lost the nREPL connection on port " port
                                              (when why (str ": " why)))}))

(defrecord NreplWire []
  ports/IWire
  (open! [_ host port]
    (try
      (let [socket (doto (Socket.) (.connect (InetSocketAddress. ^String host (int port))
                                             (int connect-timeout-ms)))
            conn   {:transport (transport/bencode socket)
                    :socket socket :port port
                    :pending (atom {}) :closed? (atom false)}]
        (doto (Thread. ^Runnable #(read-loop! conn) (str "hive-repl-wire-" port))
          (.setDaemon true)
          (.start))
        (r/ok conn))
      (catch java.io.IOException e
        (r/err :repl/unreachable {:message (str "no nREPL answers on " host ":" port
                                                " (" (ex-message e) ")")}))))
  (open? [_ conn] (boolean (and conn (not @(:closed? conn)))))
  (request! [_ conn msg {:keys [timeout-ms interrupt? on-message]}]
    (let [{:keys [transport pending closed?]} conn
          id (or (:id msg) (str (random-uuid)))
          q  (LinkedBlockingQueue.)]
      (swap! pending assoc id q)
      (try
        (if @closed?
          (lost conn nil)
          (do
            (transport/send transport (assoc msg :id id))
            (let [first-try (collect! q [] (+ (System/currentTimeMillis) timeout-ms) on-message)
                  answer    (if (and interrupt? (not (:done? first-try)) (not (:closed? first-try)))
                              (do (transport/send transport {:op "interrupt" :session (:session msg)
                                                             :interrupt-id id :id (str (random-uuid))})
                                  (assoc (collect! q (:responses first-try)
                                                   (+ (System/currentTimeMillis) interrupt-grace-ms)
                                                   on-message)
                                         :timed-out? true))
                              first-try)]
              (if (:closed? answer) (lost conn "the process ended or closed it") (r/ok answer)))))
        (catch java.io.IOException e
          (fail-pending! conn)
          (lost conn (ex-message e)))
        (finally (swap! pending dissoc id)))))
  (close! [_ conn]
    (when conn
      (fail-pending! conn)
      (try (.close ^java.io.Closeable (:transport conn)) (catch Exception _ nil))
      (try (.close ^Socket (:socket conn)) (catch Exception _ nil)))
    nil))

(defn wire [] (->NreplWire))
