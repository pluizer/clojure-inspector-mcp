(ns clojure-inspector-mcp.tools.debug
  (:require
   [clojure.string :as str]
   [clojure.pprint :as pp]
   [clojure-inspector-mcp.ui.mcp :as mcp-ui]
   [clojure-inspector-mcp.core :as dbg]
   [clojure-inspector-mcp.debugger :as d]
   [clojure-inspector-mcp.instrument :as ins]
   [clojure-inspector-mcp.enlighten :as enlighten]
   [clojure-inspector-mcp.protocol :as proto])
  (:import
   (java.io StringWriter PrintWriter)))

(declare parse-command)

(defn- read-form
  [code ns-sym]
  (when (pos? (count code))
    (binding [*ns* (find-ns (or ns-sym 'user))
              *data-readers* (merge *data-readers* dbg/debug-data-readers)]
      (read-string {:read-cond :allow} code))))

(defn- format-result
  [value]
  (with-out-str (pp/pprint value)))

(defn- wait-for-session
  ([session-id]
   (wait-for-session session-id 60000 100))
  ([session-id timeout-ms interval-ms]
   (let [deadline (+ (System/currentTimeMillis) timeout-ms)]
     (loop []
       (let [state (mcp-ui/get-session-state session-id)]
         (cond
           (nil? state)
           {:session-id session-id
            :error "Session not found."}
           (:error state) state
           (:completed state) state
           (and (:state state) (:available-commands state)) state
           (>= (System/currentTimeMillis) deadline)
           (let [remaining (- (System/currentTimeMillis)
                             (:started-at state) timeout-ms)]
             {:session-id session-id
              :error (str "Timeout waiting for breakpoint after "
                          (/ timeout-ms 1000) "s.")
              :compilation-ms remaining})
           :else (do (Thread/sleep interval-ms) (recur))))))))

(defn- tool-fn-wrapper
  [f]
  (fn [_exchange params callback]
    (try
      (f params callback)
      (catch Exception e
        (callback [(str "Error: " (.getMessage e))] true)))))

(defn- make-tool
  [name description schema tool-fn]
  {:name name
   :id (keyword (str/replace name "_" "-"))
   :description description
   :schema schema
   :tool-fn (tool-fn-wrapper tool-fn)})

(def clj_debug_eval
  (make-tool
   "clj_debug_eval"
   "Evaluate Clojure code with debug instrumentation. Use when you need to step through or verify intermediate values. Wrap forms with #dbg to instrument all sub-expressions, #break for single breakpoints. Pass a :commands sequence for automated stepping."
   {:type "object"
    :properties
    {:code {:type "string"
            :description "Clojure code to evaluate with debug instrumentation"}
     :ns {:type "string"
          :description "Namespace to evaluate in (default: user)"}
     :commands {:type "array"
                :description "Sequence of command maps for scripted debugging."
                :items {:type "object"
                        :properties
                        {:command {:type "string"
                                   :description "Command: next, continue, continue_all, in, out, here, eval, inject, inspect_prompt, stacktrace, trace, locals, quit"}
                         :code {:type "string"
                                :description "Code expression for eval, inject, or inspect_prompt"}
                         :coord {:type "array" :items {:type "integer"}
                                 :description "Coordinate vector for here"}
                         :force {:type "boolean"
                                 :description "Force override for out/here"}}}}}
    :required ["code"]}
   (fn [params callback]
     (let [{:strs [code ns commands]} params
           ns-sym (when ns (symbol ns))
           session-id (mcp-ui/start-session! code (or ns-sym 'user))]
       (if (seq commands)
         (let [final-state
               (loop [cmds commands]
                 (if-let [cmd (first cmds)]
                   (let [state (wait-for-session session-id)]
                     (if (:error state)
                       state
                       (do (mcp-ui/deliver-command! session-id (parse-command cmd))
                           (recur (rest cmds)))))
                   (let [current (mcp-ui/get-session-state session-id)
                         state (if (:completed current)
                                 current
                                 (do (mcp-ui/deliver-command! session-id {:response :continue-all})
                                     (wait-for-session session-id 120000 100)))]
                     state)))]
           (mcp-ui/end-session! session-id)
(callback [(format-result final-state)] (boolean (:error final-state)))))
          (let [state (wait-for-session session-id 30000 100)]
           (if (:error state)
             (do (mcp-ui/end-session! session-id)
                 (callback [(format-result state)] true))
             (do (mcp-ui/deliver-command! session-id {:response :continue-all})
                 (let [final (wait-for-session session-id 120000 100)]
                   (mcp-ui/end-session! session-id)
                   (callback [(format-result final)] (boolean (:error final)))))))))))

(def clj_debug_session_start
  (make-tool
   "clj_debug_session_start"
   "Start an interactive debug session. Returns a session-id and the first breakpoint state including coordinate, current value, locals, and available commands."
   {:type "object"
    :properties
    {:code {:type "string"
            :description "Clojure code to evaluate with debug instrumentation"}
     :ns {:type "string"
          :description "Namespace to evaluate in (default: user)"}}
    :required ["code"]}
   (fn [params callback]
     (let [{:strs [code ns]} params
           ns-sym (when ns (symbol ns))
           _ (when-not (re-find #"#dbg|#break" (or code ""))
               (.println System/err
                 (str "Warning: code does not contain #dbg or #break."
                      " The session will complete without pausing.")))
           session-id (mcp-ui/start-session! code (or ns-sym 'user))
           state (wait-for-session session-id 30000 100)]
       (if (:error state)
         (do (mcp-ui/end-session! session-id)
             (callback [(format-result state)] true))
         (callback [(format-result state)] false))))))

(def clj_debug_session_step
  (make-tool
   "clj_debug_session_step"
   "Issue a debug command in an active session. Commands: next, in, out, continue, continue_all, eval, inject, locals, inspect, inspect_prompt, stacktrace, trace, quit."
   {:type "object"
    :properties
    {:session_id {:type "string"
                  :description "Session ID from clj_debug_session_start"}
     :command {:type "string"
               :description "Debug command keyword"}
     :code {:type "string"
            :description "Expression string for eval, inject, or inspect_prompt"}
     :coord {:type "array" :items {:type "integer"}
             :description "Coordinate vector for here"}
     :force {:type "boolean"
             :description "Force override for out/here commands"}}
    :required ["session_id" "command"]}
   (fn [params callback]
     (let [{:strs [session_id command code coord force]} params
           cmd-map (cond-> {:response (-> command (str/replace "_" "-") keyword)}
                     code (assoc :code code)
                     coord (assoc :coord (vec coord))
                     force (assoc :force? true))
           state (mcp-ui/deliver-command! session_id cmd-map)]
       (if state
         (callback [(format-result state)] (boolean (:error state)))
         (callback [(str "Session not found: " session_id)] true))))))

(def clj_debug_session_end
  (make-tool
   "clj_debug_session_end"
   "Clean up an active debug session."
   {:type "object"
    :properties
    {:session_id {:type "string"
                  :description "Session ID to end"}}
    :required ["session_id"]}
   (fn [params callback]
     (let [{:strs [session_id]} params]
       (if (mcp-ui/end-session! session_id)
         (callback ["Session ended."] false)
         (callback [(str "No active session with ID: " session_id)] false))))))

(def clj_debug_list_sessions
  (make-tool
   "clj_debug_list_sessions"
   "List all active debug sessions with their status."
   {:type "object" :properties {} :required []}
   (fn [params callback]
     (let [sessions (mcp-ui/list-sessions)]
       (callback [(format-result sessions)] false)))))

(def clj_debug_instrument
  (make-tool
   "clj_debug_instrument"
   "Instrument a Clojure form for debugging without evaluating it. Shows what the instrumented code looks like."
   {:type "object"
    :properties
    {:code {:type "string"
            :description "Clojure code containing #dbg, #break, #dbg!, or #break! reader macros"}
     :ns {:type "string"
          :description "Namespace for resolving symbols (default: user)"}
     :debug_type {:type "string"
                  :description "Override debug type: dbg, break, dbg!, break!"
                  :enum ["dbg" "break" "dbg!" "break!"]}}
    :required ["code"]}
   (fn [params callback]
     (let [{:strs [code ns debug_type]} params
           ns-sym (when ns (symbol ns))
           reader-var (case debug_type
                        "dbg" #'d/debug-reader
                        "break" #'d/breakpoint-reader
                        "dbg!" #'d/debug-on-exception-reader
                        "break!" #'d/break-on-exception-reader
                        nil)
           form (if reader-var
                  (binding [*ns* (find-ns (or ns-sym 'user))]
                    (read-string {:read-cond :allow} code))
                  (read-form code (or ns-sym 'user)))
           tagged (if reader-var
                    (case debug_type
                      ("dbg" "dbg!")
                      (ins/tag-form
                       (ins/tag-form-recursively form reader-var)
                       (case debug_type
                         "dbg" #'d/breakpoint-if-interesting-with-initial-debug-bindings
                         "dbg!" #'d/breakpoint-if-exception-with-initial-debug-bindings))
                      ("break" "break!")
                      (ins/tag-form form reader-var true))
                    form)
           instrumented (dbg/instrument tagged)]
       (callback [(with-out-str (pp/pprint instrumented))] false)))))

(def clj_debug_trace
  (make-tool
   "clj_debug_trace"
   "Evaluate Clojure code in trace mode. Every intermediate value is printed without pausing. Useful for understanding data flow at a glance."
   {:type "object"
    :properties
    {:code {:type "string"
            :description "Clojure code with #dbg or #break reader macros to trace"}
     :ns {:type "string"
          :description "Namespace to evaluate in (default: user)"}}
    :required ["code"]}
   (fn [params callback]
     (let [{:strs [code ns]} params
           ns-sym (when ns (symbol ns))
           form (read-form code (or ns-sym 'user))
           sw (StringWriter.)
           pw (PrintWriter. sw)]
       (binding [*out* pw *err* pw
                 d/*debug-ui* (reify
                                proto/DebugUI
                                (display-break [_ _])
                                (read-command [_ _ _] :continue-all)
                                (display-eval-result [_ _ _])
                                (display-stacktrace [_ _])
                                (display-inspect [_ _] "")
                                (display-trace [_ _ _ _]))
                 d/*skip-breaks* (atom {:mode :trace})]
         (let [result (d/instrument-and-eval form)]
           (.flush pw)
           (callback [(str "Trace output:\n" (str sw)
                           "\n\nFinal result:\n" (pr-str result))]
                     false)))))))

(def clj_debug_enlighten
  (make-tool
   "clj_debug_enlighten"
   "Evaluate Clojure code in enlighten mode. Values 'light up' during evaluation. Do NOT use #dbg/#break reader macros with enlighten — pass plain Clojure code instead."
   {:type "object"
    :properties
    {:code {:type "string"
            :description "Clojure code to evaluate in enlighten mode. Pass PLAIN code — no #dbg/#break."}
     :ns {:type "string"
          :description "Namespace to evaluate in (default: user)"}}
    :required ["code"]}
   (fn [params callback]
     (let [{:strs [code ns]} params
           ns-sym (when ns (symbol ns))
           _ (when (re-find #"#dbg|#break|#dbg\!|#break\!" (or code ""))
               (.println System/err
                 (str "Warning: enlighten mode detected #dbg/#break reader macro."
                      " Pass plain Clojure code for best results.")))
           form (when (pos? (count code))
                  (binding [*ns* (find-ns (or ns-sym 'user))]
                    (read-string {:read-cond :allow} code)))
           trace-lines (atom [])]
       (binding [d/*debug-ui* (reify
                                proto/DebugUI
                                (display-break [_ _])
                                (read-command [_ _ _] :continue-all)
                                (display-eval-result [_ _ _])
                                (display-stacktrace [_ _])
                                (display-inspect [_ _] "")
                                (display-trace [_ depth form-text value-str]
                                  (swap! trace-lines conj
                                    (str (apply str (repeat (dec depth) "| "))
                                         form-text " => " value-str))))]
         (let [result (enlighten/eval-with-enlighten form)]
           (callback [(str "Enlighten trace:\n"
                           (str/join "\n" @trace-lines)
                           "\n\nFinal result:\n" (pr-str result))]
                     false)))))))

(defn- parse-command
  [cmd-map]
  (let [cmd (keyword (str/replace (or (:command cmd-map) (get cmd-map "command")) "_" "-"))
        code (or (:code cmd-map) (get cmd-map "code"))
        coord (or (:coord cmd-map) (get cmd-map "coord"))
        force (or (:force cmd-map) (get cmd-map "force"))
        coord-vec (when coord (vec coord))]
    (cond-> {:response cmd}
      code (assoc :code code)
      coord-vec (assoc :coord coord-vec)
      force (assoc :force? true))))

(def tools
  [clj_debug_eval
   clj_debug_session_start
   clj_debug_session_step
   clj_debug_session_end
   clj_debug_list_sessions
   clj_debug_instrument
   clj_debug_trace
   clj_debug_enlighten])
