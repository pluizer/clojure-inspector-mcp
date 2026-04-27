(ns clojure-inspector-mcp.tools-debug-test
  (:require
   [clojure.test :as t]
   [clojure.string :as str]
   [clojure-inspector-mcp.tools.core :as tools]
   [clojure-inspector-mcp.ui.mcp :as mcp-ui]
   [clojure-inspector-mcp.test-helpers :refer [find-tool call-tool]]))

(defn ensure-no-sessions
  []
  (doseq [[sid] @mcp-ui/sessions]
    (mcp-ui/end-session! sid))
  (let [deadline (+ (System/currentTimeMillis) 5000)]
    (loop []
      (when (and (seq @mcp-ui/sessions) (< (System/currentTimeMillis) deadline))
        (Thread/sleep 100)
        (recur)))))

(t/use-fixtures :each (fn [f]
                        (ensure-no-sessions)
                        (f)
                        (ensure-no-sessions)))

;; ── clj_debug_eval ──

(t/deftest eval-plain-form
  (let [[result error] (call-tool (find-tool "clj_debug_eval") {"code" "(+ 1 2)"})]
    (t/is (false? error))
    (t/is (re-find #":final-result \"3\"" result))))

(t/deftest eval-dbg-form
  (let [[result error] (call-tool (find-tool "clj_debug_eval") {"code" "#dbg (+ 1 2)"})]
    (t/is (false? error))
    (t/is (re-find #":final-result \"3\"" result))))

(t/deftest eval-with-commands
  (let [[result error] (call-tool (find-tool "clj_debug_eval")
                                  {"code" "#dbg (let [x 1 y 2] (+ x y))"
                                   "commands" [{"command" "in"}
                                               {"command" "next"}
                                               {"command" "continue"}]})]
    (t/is (false? error))
    (t/is (re-find #":final-result \"3\"" result))))

(t/deftest eval-with-inject
  (let [[result error] (call-tool (find-tool "clj_debug_eval")
                                  {"code" "#dbg (+ 1 2)"
                                   "commands" [{"command" "inject" "code" "999"}
                                               {"command" "continue"}]})]
    (t/is (false? error))
    (t/is (re-find #":final-result \"999\"" result))))

(t/deftest eval-empty-string
  (let [[result error] (call-tool (find-tool "clj_debug_eval") {"code" ""})]
    (t/is (false? error))))

(t/deftest eval-invalid-code
  (let [[result error] (call-tool (find-tool "clj_debug_eval") {"code" "(+ 1 "})]
    (t/is (true? error))))

(t/deftest eval-locals-command
  (let [[result error] (call-tool (find-tool "clj_debug_eval")
                                  {"code" "#dbg (let [x 42] (+ x 1))"
                                   "commands" [{"command" "in"}
                                               {"command" "locals"}
                                               {"command" "continue"}]})]
    (t/is (false? error))
    (t/is (re-find #":final-result \"43\"" result))))

(t/deftest eval-eval-command-produces-event
  (let [[result error] (call-tool (find-tool "clj_debug_eval")
                                  {"code" "#dbg (let [x 1] (+ x 2))"
                                   "commands" [{"command" "eval" "code" "(+ x 10)"}
                                               {"command" "continue"}]})]
    (t/is (false? error))
    (t/is (re-find #"eval-result" result))))

;; ── Session start/step ──

(t/deftest session-start-returns-breakpoint
  (let [[result error] (call-tool (find-tool "clj_debug_session_start")
                                  {"code" "#dbg (+ 1 2)"})]
    (t/is (false? error))
    (t/is (re-find #":session-id" result))
    (t/is (re-find #":active\s+true" result))))

(t/deftest session-step-continue-completes
  (let [[result error] (call-tool (find-tool "clj_debug_session_start")
                                  {"code" "#dbg (+ 1 2)"})]
    (t/is (false? error))
    (let [sid (second (re-find #":session-id \"([^\"]+)\"" (or result "")))]
      (t/is sid "session-id should be present")
      (let [[step-result step-error] (call-tool (find-tool "clj_debug_session_step")
                                                 {"session_id" sid "command" "continue"})]
        (t/is (false? step-error))
        (t/is (re-find #":completed\s+true" step-result))))))

(t/deftest session-step-nonexistent
  (let [[result error] (call-tool (find-tool "clj_debug_session_step")
                                  {"session_id" "nonexistent" "command" "continue"})]
    (t/is (true? error))
    (t/is (re-find #"Session not found" result))))

;; ── Session end ──

(t/deftest end-active-session
  (let [[result error] (call-tool (find-tool "clj_debug_session_start")
                                  {"code" "#dbg (+ 1 2)"})]
    (t/is (false? error))
    (let [sid (second (re-find #":session-id \"([^\"]+)\"" (or result "")))]
      (t/is sid "should have session-id")
      (let [[end-result end-error] (call-tool (find-tool "clj_debug_session_end")
                                              {"session_id" sid})]
        (t/is (false? end-error))
        (t/is (re-find #"Session ended" end-result))))))

(t/deftest end-nonexistent-session
  (let [[result error] (call-tool (find-tool "clj_debug_session_end")
                                  {"session_id" "nonexistent"})]
    (t/is (false? error))
    (t/is (re-find #"No active session" result))))

;; ── List sessions ──

(t/deftest list-sessions-empty
  (let [[result error] (call-tool (find-tool "clj_debug_list_sessions") {})]
    (t/is (false? error))))

;; ── Instrument ──

(t/deftest instrument-dbg-form
  (let [[result error] (call-tool (find-tool "clj_debug_instrument")
                                  {"code" "#dbg (+ 1 (* 2 3))"})]
    (t/is (false? error))
    (t/is (string? result))
    (t/is (re-find #"breakpoint" result)
          "instrumented form should contain breakpoint references")))

(t/deftest instrument-plain-form
  (let [[result error] (call-tool (find-tool "clj_debug_instrument")
                                  {"code" "(+ 1 2)"})]
    (t/is (false? error))
    (t/is (string? result))))

(t/deftest instrument-with-debug-type
  (let [[result error] (call-tool (find-tool "clj_debug_instrument")
                                  {"code" "(+ 1 2)" "debug_type" "break"})]
    (t/is (false? error))
    (t/is (string? result))))

;; ── Trace ──

(t/deftest trace-plain-form
  (let [[result error] (call-tool (find-tool "clj_debug_trace")
                                  {"code" "(+ 1 2)"})]
    (t/is (false? error))
    (t/is (re-find #"3" result))))

(t/deftest trace-dbg-form
  (let [[result error] (call-tool (find-tool "clj_debug_trace")
                                  {"code" "#dbg (+ 1 2)"})]
    (t/is (false? error))
    (t/is (re-find #"3" result))))

(t/deftest trace-shows-intermediates
  (let [[result error] (call-tool (find-tool "clj_debug_trace")
                                  {"code" "#dbg (let [x 3] (+ x 2))"})]
    (t/is (false? error))
    (t/is (re-find #"Final result:" result))
    (t/is (> (count (re-seq #"=>" result)) 1)
          "trace should show multiple intermediate values")))

;; ── Enlighten ──

(t/deftest enlighten-plain-form
  (let [[result error] (call-tool (find-tool "clj_debug_enlighten")
                                  {"code" "(+ 1 2)"})]
    (t/is (false? error))
    (t/is (re-find #"3" result))))

(t/deftest enlighten-shows-intermediates
  (let [[result error] (call-tool (find-tool "clj_debug_enlighten")
                                  {"code" "(reduce + (range 5))"})]
    (t/is (false? error))
    (t/is (re-find #"10" result))
    (t/is (> (count (re-seq #"=>" result)) 1))))

(t/deftest enlighten-threading-macro
  (let [[result error] (call-tool (find-tool "clj_debug_enlighten")
                                  {"code" "(->> (range 1 6) (reduce +))"})]
    (t/is (false? error))
    (t/is (re-find #"15" result))))
