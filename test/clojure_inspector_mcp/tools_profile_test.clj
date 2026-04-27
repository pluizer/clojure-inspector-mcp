(ns clojure-inspector-mcp.tools-profile-test
  (:require
   [clojure.test :as t]
   [clojure-inspector-mcp.tools.core :as tools]
   [clojure-inspector-mcp.profile :as prof]
   [clojure-inspector-mcp.test-helpers :refer [find-tool call-tool]]))

(t/use-fixtures :each (fn [f]
                        (prof/unprofile-all)
                        (prof/clear)
                        (f)
                        (prof/unprofile-all)
                        (prof/clear)))

(t/deftest profile-var-simple
  (let [[result error] (call-tool (find-tool "clj_profile_profile_var")
                                  {"var_name" "clojure.string/join"})]
    (t/is (false? error))
    (t/is (contains? (prof/profiled-vars) (find-var 'clojure.string/join)))))

(t/deftest profile-var-nonexistent
  (let [[result error] (call-tool (find-tool "clj_profile_profile_var")
                                  {"var_name" "no.ns/fn123"})]
    (t/is (true? error))))

(t/deftest unprofile-var
  (call-tool (find-tool "clj_profile_profile_var") {"var_name" "clojure.string/join"})
  (t/is (contains? (prof/profiled-vars) (find-var 'clojure.string/join)))
  (let [[result error] (call-tool (find-tool "clj_profile_unprofile_var")
                                  {"var_name" "clojure.string/join"})]
    (t/is (false? error))
    (t/is (not (contains? (prof/profiled-vars) (find-var 'clojure.string/join))))))

(t/deftest profile-ns-simple
  (let [[result error] (call-tool (find-tool "clj_profile_profile_ns")
                                  {"ns" "clojure.string"})]
    (t/is (false? error))
    (t/is (contains? (prof/profiled-nses) (find-ns 'clojure.string)))))

(t/deftest profile-ns-invalid
  (let [[result error] (call-tool (find-tool "clj_profile_profile_ns")
                                  {"ns" "does.not.exist"})]
    (t/is (true? error))))

(t/deftest unprofile-ns
  (call-tool (find-tool "clj_profile_profile_ns") {"ns" "clojure.string"})
  (t/is (contains? (prof/profiled-nses) (find-ns 'clojure.string)))
  (let [[result error] (call-tool (find-tool "clj_profile_unprofile_ns")
                                  {"ns" "clojure.string"})]
    (t/is (false? error))
    (t/is (not (contains? (prof/profiled-nses) (find-ns 'clojure.string))))))

(t/deftest summary-empty
  (let [[result error] (call-tool (find-tool "clj_profile_summary") {})]
    (t/is (false? error))))

(t/deftest summary-with-data
  (call-tool (find-tool "clj_profile_profile_ns") {"ns" "clojure.string"})
  (eval '(clojure.string/join "," ["a" "b" "c"]))
  (let [[result error] (call-tool (find-tool "clj_profile_summary") {})]
    (t/is (false? error))
    (t/is (re-find #":name" result))))

(t/deftest clear-after-data
  (call-tool (find-tool "clj_profile_profile_ns") {"ns" "clojure.string"})
  (eval '(clojure.string/join "," ["a" "b"]))
  (call-tool (find-tool "clj_profile_clear") {})
  (let [[result error] (call-tool (find-tool "clj_profile_summary") {})]
    (t/is (false? error))
    (t/is (not (re-find #":n\s+\d+" result))
          "after clear, summary should have no call counts")))

(t/deftest profile-eval-simple
  (let [[result error] (call-tool (find-tool "clj_profile_eval")
                                  {"code" "(join \",\" [\"a\" \"b\"])"
                                   "ns" "clojure.string"})]
    (t/is (false? error))
    (t/is (re-find #"a,b" result))))

(t/deftest profile-eval-invalid-code
  (let [[result error] (call-tool (find-tool "clj_profile_eval")
                                  {"code" "(+ 1 "})]
    (t/is (true? error))))

(t/deftest profile-eval-nonexistent-ns
  (let [[result error] (call-tool (find-tool "clj_profile_eval")
                                  {"code" "(+ 1 2)" "ns" "does.not.exist"})]
    (t/is (true? error))
    (t/is (re-find #"(?i)namespace not found" (str result)))))

(t/deftest profile-eval-cleaned-up
  (call-tool (find-tool "clj_profile_eval")
             {"code" "(join \",\" [\"a\" \"b\"])" "ns" "clojure.string"})
  (t/is (empty? (prof/profiled-vars))
        "profiled vars should be cleaned up after eval"))

(t/deftest profile-eval-with-keep
  (prof/unprofile-all) (prof/clear)
  (let [[result error] (call-tool (find-tool "clj_profile_eval")
                                  {"code" "(join \",\" [\"a\" \"b\"])"
                                   "ns" "clojure.string"
                                   "keep" true})]
    (t/is (false? error))
    (t/is (seq (prof/profiled-vars))
          "with :keep=true, profiled vars should remain"))
  (prof/unprofile-all) (prof/clear))
