(ns clojure-inspector-mcp.trace
  (:require
   [orchard.trace :as t]))

(def ^:private unsafe-trace-vars
  "Vars that would cause infinite recursion if traced because the tracing
   infrastructure itself depends on them."
  #{'clojure.string/join
    'clojure.core/str})

(defn- unsafe-to-trace?
  [v]
  (let [ns-sym (.name ^clojure.lang.Namespace (.ns v))
        sym (.sym v)]
    (contains? unsafe-trace-vars (symbol (str ns-sym) (str sym)))))

(defn trace-var
  [v]
  (when (unsafe-to-trace? v)
    (throw (ex-info "Cannot trace this var: it is used internally by the tracing infrastructure."
                    {:var (str (.ns ^clojure.lang.Var v) "/" (.sym ^clojure.lang.Var v))
                     :reason "Use trace-ns on the namespace instead, which safely skips unsafe vars."})))
  (t/trace-var* v))

(defn untrace-var
  [v]
  (t/untrace-var* v))

(defn trace-ns
  [ns-sym]
  (let [ns (the-ns ns-sym)]
    (when-not ('#{clojure.core orchard.trace} (.name ns))
      (->> (ns-interns ns)
           vals
           (filter (comp fn? var-get))
           (run! (fn [v]
                   (try (trace-var v) (catch Exception _)))))
      (swap! @#'t/traced-nses conj ns)
      ns)))

(defn untrace-ns
  [ns-sym]
  (t/untrace-ns* ns-sym))

(defn untrace-all
  []
  (t/untrace-all))

(defn force-cleanup!
  []
  (try (t/untrace-all) (catch Exception _))
  (doseq [ns-sym (all-ns)
          :when (not ('#{clojure.core orchard.trace} (.-name ns-sym)))]
    (doseq [[sym v] (ns-interns ns-sym)]
      (try
        (when-let [orig (:orchard.trace/original (meta v))]
          (alter-var-root v (constantly orig))
          (alter-meta! v dissoc :orchard.trace/original))
        (catch Exception _)))))

(defn traceable?
  [v]
  (t/traceable? v))

(defn traced?
  [v]
  (t/traced? v))

(defn traced-vars
  []
  @@#'t/traced-vars)

(defn traced-nses
  []
  @@#'t/traced-nses)
