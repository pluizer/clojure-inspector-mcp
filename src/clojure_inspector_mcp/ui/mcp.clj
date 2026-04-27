(ns clojure-inspector-mcp.ui.mcp
  (:require
   [clojure-inspector-mcp.protocol :as proto]
   [clojure-inspector-mcp.debugger :as d]
   [clojure-inspector-mcp.core :as dbg]
   [clojure-inspector-mcp.trace :as trace]
   [clojure-inspector-mcp.profile :as prof]))

(defonce sessions (atom {}))

(def ^:private max-sessions 20)
(def ^:private session-timeout-ms (* 10 60 1000))
(def ^:private command-timeout-ms (* 10 60 1000))
(def ^:private breakpoint-wait-ms 15000)
(def ^:private poll-interval-ms 50)
(def ^:private completed-session-ttl-ms (* 60 1000))

(defn- generate-session-id
  []
  (str (java.util.UUID/randomUUID)))

(defn- cleanup-stale-sessions!
  []
  (let [now (System/currentTimeMillis)
        cutoff (- now session-timeout-ms)
        completed-cutoff (- now completed-session-ttl-ms)]
    (swap! sessions
           (fn [m]
             (into {} (remove (fn [[_ s]]
                                (or (< (:started-at s) cutoff)
                                    (and (:completed? s)
                                         (< (:started-at s) completed-cutoff))))
                              m))))))

(defn cleanup-all!
  []
  (trace/force-cleanup!)
  (prof/force-cleanup!))

(defn- assert-under-max-sessions!
  []
  (when (>= (count @sessions) max-sessions)
    (throw (ex-info (str "Maximum concurrent sessions reached (" max-sessions ").")
                    {:max-sessions max-sessions}))))

(defn- safe-session-update
  [session-id & kvs]
  (when (get @sessions session-id)
    (apply swap! sessions update session-id assoc kvs)))

(defn make-mcp-ui
  [session-id]
  (reify
    proto/DebugUI
    (display-break [this dbg-state]
      (safe-session-update session-id
                           :state dbg-state
                           :available-commands d/debug-commands))

    (read-command [this dbg-state available-commands]
      (safe-session-update session-id
                           :state dbg-state
                           :available-commands available-commands)
      (let [p (promise)]
        (safe-session-update session-id :command-promise p)
        (when-let [bp (:breakpoint-promise (get @sessions session-id))]
          (try (deliver bp true) (catch IllegalStateException _)))
        (when (:completed? (get @sessions session-id))
          (when-let [bp (:breakpoint-promise (get @sessions session-id))]
            (try (deliver bp true) (catch IllegalStateException _)))
          (deliver p {:response :quit}))
        (let [result (deref p command-timeout-ms ::timeout)]
          (if (= result ::timeout)
            (do
              (safe-session-update session-id
                                   :completed? true
                                   :error (ex-info "Session timed out." {:session-id session-id}))
              {:response :quit})
            result))))

    (display-eval-result [this expr result]
      (safe-session-update session-id
                           :events (conj (get-in @sessions [session-id :events])
                                         {:type :eval-result :expr expr :result result})))

    (display-stacktrace [this trace]
      (safe-session-update session-id
                           :events (conj (get-in @sessions [session-id :events])
                                         {:type :stacktrace :trace trace})))

    (display-inspect [this value]
      (let [inspected (d/pr-short value)]
        (safe-session-update session-id
                             :events (conj (get-in @sessions [session-id :events])
                                           {:type :inspect :value inspected}))
        inspected))

    (display-trace [this depth form-string value-string]
      (safe-session-update session-id
                           :events (conj (get-in @sessions [session-id :events])
                                         {:type :trace :depth depth :form form-string :value value-string})))))

(defn start-session!
  [code ns-sym]
  (cleanup-stale-sessions!)
  (cleanup-all!)
  (assert-under-max-sessions!)
  (let [session-id (generate-session-id)
        bp-promise (promise)]
    (swap! sessions assoc session-id
           {:session-id session-id
            :code code
            :ns-sym ns-sym
            :thread nil
            :command-promise nil
            :breakpoint-promise bp-promise
            :state nil
            :available-commands #{}
            :events []
            :completed? false
            :final-result nil
            :error nil
            :started-at (System/currentTimeMillis)})
    (let [ui (make-mcp-ui session-id)
          fut (future
                (binding [*out* (java.io.StringWriter.)
                          *err* (java.io.StringWriter.)]
                  (try
                    (let [result (dbg/eval-with-debug code ui ns-sym)]
                      (safe-session-update session-id
                                           :completed? true
                                           :final-result (d/pr-short result)
                                           :state nil
                                           :available-commands #{}))
                    (catch Throwable t
                      (safe-session-update session-id
                                           :completed? true
                                           :error t
                                           :state nil
                                           :available-commands #{})))))]
      (safe-session-update session-id :thread fut)
      session-id)))

(defn end-session!
  [session-id]
  (cleanup-stale-sessions!)
  (if-let [s (get @sessions session-id)]
    (do
      (when-not (:completed? s)
        (when-let [cp (:command-promise s)]
          (try (deliver cp {:response :quit}) (catch IllegalStateException _)))
        (when-let [bp (:breakpoint-promise s)]
          (try (deliver bp true) (catch IllegalStateException _)))
        (safe-session-update session-id :completed? true))
      (future
        (Thread/sleep 1000)
        (swap! sessions dissoc session-id))
      true)
    false))

(defn- clean-state
  [session-id]
  (when-let [s (get @sessions session-id)]
    {:session-id session-id
     :active (not (:completed? s))
     :completed (:completed? s)
     :code (:code s)
     :ns-sym (str (:ns-sym s))
     :state (when (:state s)
              (select-keys (:state s)
                           [:coor :debug-value :locals :code
                            :original-ns :file :line :column :forms]))
     :available-commands (vec (:available-commands s))
     :events (vec (:events s))
     :final-result (:final-result s)
     :error (when (:error s) (str (pr-str (:error s))))
     :started-at (:started-at s)}))

(defn get-session-state
  [session-id]
  (cleanup-stale-sessions!)
  (clean-state session-id))

(defn list-sessions
  []
  (cleanup-stale-sessions!)
  (->> @sessions vals (map :session-id) (map clean-state)))

(defn deliver-command!
  [session-id command-map]
  (cleanup-stale-sessions!)
  (when-let [s (get @sessions session-id)]
    (if (:completed? s)
      (clean-state session-id)
      (if-let [cmd-promise (:command-promise s)]
        (do
          (deliver cmd-promise command-map)
          (let [bp-promise (promise)]
            (safe-session-update session-id :breakpoint-promise bp-promise)
            (loop [elapsed 0]
              (let [current (get @sessions session-id)]
                (cond
                  (:completed? current) (clean-state session-id)
                  (realized? bp-promise) (clean-state session-id)
                  (>= elapsed breakpoint-wait-ms) (clean-state session-id)
                  :else (do (Thread/sleep poll-interval-ms)
                            (recur (+ elapsed poll-interval-ms))))))))
        (loop [elapsed 0]
          (let [current (get @sessions session-id)]
            (cond
              (:completed? current) (clean-state session-id)
              (:command-promise current) (deliver-command! session-id command-map)
              (>= elapsed breakpoint-wait-ms) (clean-state session-id)
              :else (do (Thread/sleep poll-interval-ms)
                        (recur (+ elapsed poll-interval-ms))))))))))
