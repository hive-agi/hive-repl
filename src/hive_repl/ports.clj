(ns hive-repl.ports
  "What the REPL service needs from the outside. Every method that can fail
   for an expected reason answers a hive-dsl Result.")

(defprotocol ILauncher
  "Starts, identifies and stops nREPL JVMs."
  (launch! [this spec]
    "Start the JVM SPEC describes ({:id :dir :aliases :extras :heap}) and wait
     until it announces its nREPL. ok {:port :pid :proc-start :log}.")
  (standing [this jvm]
    "What is known of JVM's process: :ours (running and proven to be the one we
     started), :unproven (a process with that pid runs, ownership unknown) or
     :gone.")
  (stop! [this jvm]
    "Stop JVM's process, only when its standing is :ours. ok {:stopped? bool
     :standing kw}. Never signals an unproven process."))

(defprotocol IWire
  "An nREPL connection shared by many nREPL sessions."
  (open! [this host port] "ok conn.")
  (open? [this conn])
  (request! [this conn msg opts]
    "Send MSG and collect its responses. OPTS :timeout-ms, :interrupt? (on
     timeout interrupt the eval), :on-message (called with each response as it
     arrives). ok {:responses [..] :done? bool}.")
  (close! [this conn]))

(defprotocol IHost
  "Facts about this machine and about who is alive on it."
  (now [this] "Epoch ms.")
  (free-mb [this] "Available memory in MB, or nil when unknown.")
  (project-root [this dir]
    "The canonical project directory DIR belongs to, or nil when DIR is not a
     directory.")
  (project-deps [this root]
    "{:hash string :aliases #{alias names declared}} of ROOT's deps files.")
  (rss-mb [this pid] "Resident memory of PID in MB, or nil when unknown.")
  (owner-status [this owner] ":live, :parked, :dead or :unknown.")
  (publish-port! [this dir port]
    "Write DIR/.nrepl-port unless it already names a port that answers.")
  (retract-port! [this dir port]
    "Delete DIR/.nrepl-port when it still names PORT."))

(defprotocol ILedger
  "The JVMs this host started, kept across a host restart."
  (load-jvms [this])
  (save-jvms! [this jvms])
  (release! [this]))
