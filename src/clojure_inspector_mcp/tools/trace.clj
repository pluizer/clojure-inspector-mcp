(ns clojure-inspector-mcp.tools.trace
  (:require
   [clojure.pprint :as pp]
   [clojure.string :as str]
   [clojure-inspector-mcp.trace :as trace])
  (:import
   (java.io StringWriter PrintWriter)))

(defn- format-result
  [value]
  (with-out-str (pp/pprint value)))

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

(def clj_trace_trace_var
  (make-tool
   "clj_trace_trace_var"
   "Trace a specific var by wrapping it with a tracing wrapper that prints function calls and return values."
   {:type "object"
    :properties
    {:var_name {:type "string"
                :description "Fully qualified var name, e.g. clojure.string/join"}}
    :required ["var_name"]}
   (fn [params callback]
     (let [{:strs [var_name]} params
           v (resolve (symbol var_name))]
       (if v
         (callback [(format-result (trace/trace-var v))] false)
         (callback [(str "Var not found: " var_name)] true))))))

(def clj_trace_untrace_var
  (make-tool
   "clj_trace_untrace_var"
   "Remove tracing wrapper from a previously traced var, restoring the original function."
   {:type "object"
    :properties
    {:var_name {:type "string"
                :description "Fully qualified var name"}}
    :required ["var_name"]}
   (fn [params callback]
     (let [{:strs [var_name]} params
           v (resolve (symbol var_name))]
       (if v
         (callback [(format-result (trace/untrace-var v))] false)
         (callback [(str "Var not found: " var_name)] true))))))

(def clj_trace_trace_ns
  (make-tool
   "clj_trace_trace_ns"
   "Trace all function-holding vars in the given namespace. Skips clojure.core and orchard.trace."
   {:type "object"
    :properties
    {:ns {:type "string"
          :description "Namespace name, e.g. clojure.string"}}
    :required ["ns"]}
   (fn [params callback]
     (let [{:strs [ns]} params
           ns-sym (symbol ns)]
       (callback [(format-result (trace/trace-ns ns-sym))] false)))))

(def clj_trace_untrace_ns
  (make-tool
   "clj_trace_untrace_ns"
   "Remove tracing wrappers from all vars in the given namespace."
   {:type "object"
    :properties
    {:ns {:type "string"
          :description "Namespace name, e.g. clojure.string"}}
    :required ["ns"]}
   (fn [params callback]
     (let [{:strs [ns]} params
           ns-sym (symbol ns)]
       (callback [(format-result (trace/untrace-ns ns-sym))] false)))))

(def clj_trace_eval
  (make-tool
   "clj_trace_eval"
   "Trace a namespace, evaluate code, and capture trace output in one call. Automatically cleans up tracing wrappers afterward."
   {:type "object"
    :properties
    {:code {:type "string"
            :description "Clojure code to evaluate"}
     :ns {:type "string"
          :description "Namespace to trace and evaluate in (default: user)"}}
    :required ["code"]}
   (fn [params callback]
     (let [{:strs [code ns]} params
           ns-sym (symbol (or ns "user"))
           target-ns (find-ns ns-sym)]
       (when-not target-ns
         (throw (ex-info (str "Namespace not found: " ns-sym)
                         {:ns (str ns-sym)})))
       (let [sw (StringWriter.)
             pw (PrintWriter. sw)
             eval-result (atom nil)]
         (trace/trace-ns ns-sym)
         (try
           (binding [*ns* target-ns *out* pw *err* pw]
             (reset! eval-result (eval (read-string code))))
           (.flush pw)
           (callback [(str "Trace output:\n" (str sw)
                           "\n\nEval result:\n" (pr-str @eval-result))]
                     false)
           (catch Exception e
             (.flush pw)
             (callback [(str "Trace output:\n" (str sw)
                             "\n\nError during eval: " (.getMessage e))]
                       true))
           (finally
             (try (trace/untrace-all) (catch Exception _)))))))))

(def tools
  [clj_trace_trace_var
   clj_trace_untrace_var
   clj_trace_trace_ns
   clj_trace_untrace_ns
   clj_trace_eval])
