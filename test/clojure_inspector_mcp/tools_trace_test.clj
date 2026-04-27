(ns clojure-inspector-mcp.tools-trace-test
  (:require
   [clojure.test :as t]
   [clojure-inspector-mcp.tools.core :as tools]
   [clojure-inspector-mcp.trace :as trace]
   [clojure-inspector-mcp.test-helpers :refer [find-tool call-tool]]))

(t/use-fixtures :each (fn [f]
                        (trace/untrace-all)
                        (f)
                        (trace/untrace-all)))

(t/deftest trace-var-simple
  (let [upper-var (resolve 'clojure.string/upper-case)
        [result error] (call-tool (find-tool "clj_trace_trace_var")
                                  {"var_name" "clojure.string/upper-case"})]
    (t/is (false? error))
    (t/is (contains? (trace/traced-vars) upper-var))))

(t/deftest trace-var-nonexistent
  (let [[result error] (call-tool (find-tool "clj_trace_trace_var")
                                  {"var_name" "clojure.string/nonexistent"})]
    (t/is (true? error))))

(t/deftest trace-var-macro-skipped
  (let [[result error] (call-tool (find-tool "clj_trace_trace_var")
                                  {"var_name" "clojure.core/when"})]
    (t/is (false? error) "tracing a macro should not error")
    (t/is (not (contains? (trace/traced-vars) (find-var 'clojure.core/when)))
          "macros should not be traced")))

(t/deftest trace-var-unsafe-refused
  (let [[result error] (call-tool (find-tool "clj_trace_trace_var")
                                  {"var_name" "clojure.string/join"})]
    (t/is (true? error))
    (t/is (re-find #"Cannot trace" result))))

(t/deftest untrace-var
  (call-tool (find-tool "clj_trace_trace_var") {"var_name" "clojure.string/upper-case"})
  (let [v (resolve 'clojure.string/upper-case)]
    (t/is (contains? (trace/traced-vars) v))
    (let [[result error] (call-tool (find-tool "clj_trace_untrace_var")
                                    {"var_name" "clojure.string/upper-case"})]
      (t/is (false? error))
      (t/is (not (contains? (trace/traced-vars) v))))))

(t/deftest trace-ns-simple
  (let [[result error] (call-tool (find-tool "clj_trace_trace_ns")
                                  {"ns" "clojure.string"})]
    (t/is (false? error))
    (t/is (contains? (trace/traced-nses) (find-ns 'clojure.string)))))

(t/deftest trace-ns-invalid
  (let [[result error] (call-tool (find-tool "clj_trace_trace_ns")
                                  {"ns" "clojure.nonexistent.ns"})]
    (t/is (true? error))))

(t/deftest untrace-ns
  (call-tool (find-tool "clj_trace_trace_ns") {"ns" "clojure.string"})
  (t/is (seq (trace/traced-nses)))
  (let [[result error] (call-tool (find-tool "clj_trace_untrace_ns")
                                  {"ns" "clojure.string"})]
    (t/is (false? error))))

(t/deftest trace-eval-simple
  (let [[result error] (call-tool (find-tool "clj_trace_eval")
                                  {"code" "(union #{:a} #{:b})"
                                   "ns" "clojure.set"})]
    (t/is (false? error))
    (t/is (re-find #":a" result))
    (t/is (re-find #":b" result))))

(t/deftest trace-eval-cleaned-up
  (call-tool (find-tool "clj_trace_eval")
             {"code" "(union #{:a} #{:b})" "ns" "clojure.set"})
  (t/is (empty? (trace/traced-vars))
        "traced vars should be cleaned up after eval"))

(t/deftest trace-eval-invalid-code
  (let [[result error] (call-tool (find-tool "clj_trace_eval")
                                  {"code" "(union #{1" "ns" "clojure.set"})]
    (t/is (true? error))
    (t/is (empty? (trace/traced-vars))
          "cleanup after error")))

(t/deftest trace-eval-nonexistent-ns
  (let [[result error] (call-tool (find-tool "clj_trace_eval")
                                  {"code" "(+ 1 2)" "ns" "does.not.exist"})]
    (t/is (true? error))
    (t/is (re-find #"(?i)namespace not found" result))))
