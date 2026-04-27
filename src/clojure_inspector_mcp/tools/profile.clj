(ns clojure-inspector-mcp.tools.profile
  (:require
   [clojure.pprint :as pp]
   [clojure.string :as str]
   [clojure-inspector-mcp.profile :as prof]))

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

(defn- remote-profile-eval
  [port ns-sym code-str]
  (require 'nrepl.core)
  (require 'nrepl.transport)
  (let [nrepl-core (find-var 'nrepl.core/combine-responses)
        nrepl-client (find-var 'nrepl.core/client)
        nrepl-message (find-var 'nrepl.core/message)
        nrepl-transport (find-var 'nrepl.transport/tty)
        safe-code (pr-str code-str)
        remote-code
        (str "(do "
             "  (try (require (quote orchard.profile)) "
             "    (catch Exception e "
             "      (throw (ex-info \"orchard.profile not available.\" {})))) "
             "  (orchard.profile/profile-ns (quote " ns-sym ")) "
             "  (let [result (try (eval (read-string " safe-code ")) "
             "                (catch Throwable t t)) "
             "        summary (orchard.profile/summary-for-inspector)] "
             "    (orchard.profile/unprofile-all) (orchard.profile/clear) "
             "    {:result result :summary summary})))")
        t (nrepl-transport :host "localhost" :port port)
        c (nrepl-client t Long/MAX_VALUE)
        responses (nrepl-message c {:op "eval" :code remote-code})
        combined (nrepl-core responses)]
    (try (.close ^java.io.Closeable t) (catch Exception _))
    (if-let [ex (:ex combined)]
      {:error ex}
      (let [val (:value combined)]
        (if (string? val)
          (try
            (let [data (read-string val)]
              {:result (:result data) :summary (:summary data)})
            (catch Exception _ {:result val}))
          {:result val})))))

(def clj_profile_profile_var
  (make-tool
   "clj_profile_profile_var"
   "Profile a specific var by wrapping it with a timing wrapper."
   {:type "object"
    :properties
    {:var_name {:type "string"
                :description "Fully qualified var name, e.g. clojure.string/join"}}
    :required ["var_name"]}
   (fn [params callback]
     (let [{:strs [var_name]} params
           v (resolve (symbol var_name))]
       (if v
         (callback [(format-result (prof/profile-var v))] false)
         (callback [(str "Var not found: " var_name)] true))))))

(def clj_profile_unprofile_var
  (make-tool
   "clj_profile_unprofile_var"
   "Remove profiling wrapper from a previously profiled var."
   {:type "object"
    :properties
    {:var_name {:type "string"
                :description "Fully qualified var name"}}
    :required ["var_name"]}
   (fn [params callback]
     (let [{:strs [var_name]} params
           v (resolve (symbol var_name))]
       (if v
         (callback [(format-result (prof/unprofile-var v))] false)
         (callback [(str "Var not found: " var_name)] true))))))

(def clj_profile_profile_ns
  (make-tool
   "clj_profile_profile_ns"
   "Profile all function-holding vars in a namespace."
   {:type "object"
    :properties
    {:ns {:type "string"
          :description "Namespace name, e.g. clojure.string"}}
    :required ["ns"]}
   (fn [params callback]
     (let [{:strs [ns]} params
           ns-sym (symbol ns)]
       (callback [(format-result (prof/profile-ns ns-sym))] false)))))

(def clj_profile_unprofile_ns
  (make-tool
   "clj_profile_unprofile_ns"
   "Remove profiling wrappers from all vars in a namespace."
   {:type "object"
    :properties
    {:ns {:type "string"
          :description "Namespace name, e.g. clojure.string"}}
    :required ["ns"]}
   (fn [params callback]
     (let [{:strs [ns]} params
           ns-sym (symbol ns)]
       (callback [(format-result (prof/unprofile-ns ns-sym))] false)))))

(def clj_profile_summary
  (make-tool
   "clj_profile_summary"
   "Return accumulated profiling statistics."
   {:type "object" :properties {} :required []}
   (fn [params callback]
     (let [summary (prof/summary-formatted)]
       (callback [(with-out-str (pp/pprint summary))] false)))))

(def clj_profile_clear
  (make-tool
   "clj_profile_clear"
   "Clear all collected profiling timing data."
   {:type "object" :properties {} :required []}
   (fn [params callback]
     (prof/clear)
     (callback ["Profiling data cleared."] false))))

(def clj_profile_eval
  (make-tool
   "clj_profile_eval"
   "Profile a namespace, evaluate code, and return timing statistics."
   {:type "object"
    :properties
    {:code {:type "string"
            :description "Clojure code to evaluate"}
     :ns {:type "string"
          :description "Namespace to profile (default: user)"}
     :port {:type "integer"
            :description "Optional nREPL port for remote profiling"}
     :keep {:type "boolean"
            :description "Preserve profiling state after eval"}}
    :required ["code"]}
   (fn [params callback]
     (let [{:strs [code ns port keep]} params
           ns-sym (symbol (or ns "user"))]
       (if port
         (let [result (remote-profile-eval port ns-sym code)]
           (if (:error result)
             (callback [(str "Error: " (:error result))] true)
             (callback [(str "Eval result:\n" (pr-str (:result result))
                             "\n\nProfiling summary:\n"
                             (with-out-str (pp/pprint (:summary result))))]
                       false)))
         (let [target-ns (find-ns ns-sym)]
           (if (nil? target-ns)
             (callback [(str "Namespace not found: " ns-sym)] true)
             (let [eval-result (atom nil)]
               (prof/profile-ns ns-sym)
               (try
                 (binding [*ns* target-ns]
                   (reset! eval-result (eval (read-string code))))
                 (let [summary (prof/summary-formatted)]
                   (callback [(str "Eval result:\n" (pr-str @eval-result)
                                   "\n\nProfiling summary:\n"
                                   (with-out-str (pp/pprint summary)))] false))
                 (catch Exception e
                   (let [summary (prof/summary-formatted)]
                     (callback [(str "Error during eval: " (.getMessage e)
                                     "\n\nProfiling summary:\n"
                                     (with-out-str (pp/pprint summary)))] true)))
                 (finally
                   (when-not keep
                     (try (prof/unprofile-all) (catch Exception _))
                     (prof/clear))))))))))))

(def tools
  [clj_profile_profile_var
   clj_profile_unprofile_var
   clj_profile_profile_ns
   clj_profile_unprofile_ns
   clj_profile_summary
   clj_profile_clear
   clj_profile_eval])
