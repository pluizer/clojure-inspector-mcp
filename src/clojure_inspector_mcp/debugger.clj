(ns clojure-inspector-mcp.debugger
  (:require
   [clojure.string :as str]
   [clojure-inspector-mcp.instrument :as ins]
   [clojure-inspector-mcp.protocol :as proto]
   [orchard.meta :as m]
   [orchard.print]
   [orchard.stacktrace :as stacktrace])
  (:import
   (clojure_inspector_mcp DebugSupport)
   (clojure.lang Compiler$LocalBinding)))

(def ^:dynamic *debug-ui* nil)
(def ^:dynamic *skip-breaks* (atom nil))
(def ^:dynamic *tmp-locals* nil)
(def ^:dynamic *tmp-forms* (atom {}))
(def ^:dynamic *do-locals* true)
(def ^:dynamic *debug-msg* nil)

(defn- skip-breaks?
  [coor STATE__]
  (or (and STATE__ @(:skip STATE__))
      (when-let [{mode :mode skip-coords :coor
                  code-to-skip :code force? :force?} @*skip-breaks*]
        (case mode
          :all true
          :trace false
          (:deeper :before)
          (if (seq coor)
            (let [same-defn? (= code-to-skip (get-in STATE__ [:msg :code]))]
              (case mode
                :deeper (if same-defn?
                          (let [parent (take (count skip-coords) coor)]
                            (and (= (seq skip-coords) (seq parent))
                                 (> (count coor) (count parent))))
                          force?)
                :before (if same-defn?
                          (ins/coord< coor skip-coords)
                          force?)))
            false)
          false))))

(defn skip-breaks!
  ([mode]
   (skip-breaks! mode nil nil nil))
  ([mode coor code force?]
   (reset! *skip-breaks*
           (case mode
             (nil false) nil
             (:all :trace) {:mode mode}
             (:deeper :before) {:mode mode :coor coor :code code :force? force?}))))

(defn- abort!
  []
  (skip-breaks! :all)
  (throw (ex-info "Debug session aborted." {})))

(defn- filter-env
  [locals]
  (remove (fn [[k]] (re-find #"__" (name k))) locals))

(defn locals-capturer
  [env]
  `(-> {}
       ~@(for [[sym bind] (filter-env env)
               :when (instance? Compiler$LocalBinding bind)]
           `(DebugSupport/assoc ~(name sym) ~(.sym ^Compiler$LocalBinding bind)))))

(defn pr-short
  [x]
  (binding [*print-length* (or *print-length* 50)
            *print-level*  (or *print-level* 20)
            orchard.print/*max-atom-length* 500
            orchard.print/*max-total-length* 2000]
    (orchard.print/print-str x)))

(defn- eval-with-locals
  [form dbg-state]
  (let [ns (ns-name *ns*)]
    (try
      (binding [*tmp-locals* (:locals dbg-state)
                *ns* (find-ns (symbol (:original-ns dbg-state)))]
        (eval `(let ~(vec (mapcat #(list % `(get *tmp-locals* '~%))
                                  (keys *tmp-locals*)))
                 ~form)))
      (finally
        (try (in-ns ns) (catch IllegalStateException _))))))

(defn- debug-stacktrace
  [ui value]
  (let [trace (if (instance? Throwable value)
                (stacktrace/analyze value)
                [{:class "StackTrace"
                  :message "User-requested stacktrace"
                  :stacktrace (-> (Exception. "Dummy")
                                  stacktrace/analyze
                                  last :stacktrace)}])]
    (proto/display-stacktrace ui trace)))

(def debug-commands
  #{:continue :continue-all :eval :here :in :inject :locals
    :next :out :inspect :inspect-prompt :quit :stacktrace :trace})

(defn- read-debug-command
  [coor value locals STATE__]
  (let [ui *debug-ui*]
    (loop [value value
           dbg-state (assoc (:msg STATE__)
                            :debug-value (pr-short value)
                            :coor coor
                            :locals locals
                            :forms (:forms STATE__))]
      (proto/display-break ui dbg-state)
      (let [commands (cond-> debug-commands
                       (nil? (:locals dbg-state)) (disj :eval :inject :locals :inspect :inspect-prompt))
            response-raw (proto/read-command ui dbg-state commands)
            dbg-state (dissoc dbg-state :inspect)
            {:keys [code coord response force?]} (if (map? response-raw)
                                                   response-raw
                                                   {:response response-raw})]
        (case response
          :next (do (skip-breaks! :deeper (:coor dbg-state) (:code dbg-state) false)
                    value)
          :in value
          :continue (do (reset! (:skip STATE__) true) value)
          :continue-all (do (skip-breaks! :all) value)
          :out (do (skip-breaks! :deeper (butlast (:coor dbg-state)) (:code dbg-state) force?)
                   value)
          :here (do (skip-breaks! :before coord (:code dbg-state) force?)
                    value)
          :stacktrace (do (debug-stacktrace ui value) (recur value dbg-state))
          :trace (do (skip-breaks! :trace) value)
          :locals (let [result (proto/display-inspect ui (:locals dbg-state))]
                    (recur value (assoc dbg-state :inspect result)))
          :inspect (let [result (proto/display-inspect ui value)]
                     (recur value (assoc dbg-state :inspect result)))
          :inspect-prompt (let [evald (try (eval-with-locals (read-string code) dbg-state)
                                          (catch Throwable t (str "Error: " (.getMessage t))))
                                result (proto/display-inspect ui evald)]
                            (recur value (assoc dbg-state :inspect result)))
          :inject (eval-with-locals (read-string code) dbg-state)
          :eval (let [result (eval-with-locals (read-string code) dbg-state)]
                  (proto/display-eval-result ui code (pr-short result))
                  (recur value (assoc dbg-state :debug-value (pr-short result))))
          :quit (abort!)
          (do (abort!)
              (throw (ex-info "Invalid debug command." {:response-raw response-raw}))))))))

(defn print-step-indented
  [^long depth form-text value]
  (when *debug-ui*
    (proto/display-trace *debug-ui* depth (pr-str form-text) (pr-short value)))
  (println (str (apply str (repeat (dec depth) "| "))
                (if (nil? form-text) "#<missing-form>" (pr-str form-text))
                " => " (pr-short value))))

(defn break
  [coor val locals STATE__]
  (if-let [first-coor @(:session-id STATE__)]
    (when (= first-coor coor)
      (when-not @(:skip STATE__)
        (let [mode (:mode @*skip-breaks*)]
          (when-not (#{:trace :all} mode)
            (skip-breaks! false)))))
    (reset! (:session-id STATE__) coor))
  (cond
    (skip-breaks? coor STATE__) val
    (= (:mode @*skip-breaks*) :trace)
    (let [form-text (get-in STATE__ [:forms coor])]
      (print-step-indented (count coor) form-text val)
      val)
    :else
    (read-debug-command coor val locals STATE__)))

(defn apply-instrumented-maybe
  [var-fn args coor STATE__]
  (apply (if-let [instr (::instrumented (meta var-fn))]
           instr
           var-fn)
         args))

(defn looks-step-innable?
  ([form] (looks-step-innable? nil form))
  ([&env form]
   (when (and (seq? form) (symbol? (first form)))
     (let [v (resolve &env (first form))
           m (meta v)]
       (and v
            (not= 'clojure.core (:ns m))
            (not (:macro m))
            (not (:inline m)))))))

(def ^:dynamic *uninteresting-nses* #{'clojure.core})

(defn- uninteresting-form?
  [&env form]
  (or (and (symbol? form)
           (try
             (-> (resolve &env form) meta :ns ns-name *uninteresting-nses*)
             (catch Exception _ nil)))
      (and (seq? form)
           ('#{def fn* deftype* reify* monitor-enter monitor-exit} (first form)))))

(defmacro with-initial-debug-bindings
  [& body]
  `(let [~'STATE__ {:msg (or *debug-msg*
                             {:code "*unknown*"
                              :original-ns (str *ns*)
                              :file "*eval*"
                              :line nil
                              :column nil})
                    :session-id (atom nil)
                    :skip (atom false)
                    :forms @*tmp-forms*}]
     ~@body))

(defmacro expand-break
  [form {:keys [coor]} original-form]
  (let [val-form (if (looks-step-innable? &env form)
                   (let [[fn-sym & args] form]
                     `(apply-instrumented-maybe (var ~fn-sym) [~@args] ~coor ~'STATE__))
                   form)
        locals (when *do-locals*
                 (locals-capturer &env))]
    (swap! *tmp-forms* assoc coor original-form)
    `(DebugSupport/doBreak ~coor ~val-form ~locals ~'STATE__)))

(defmacro breakpoint
  [form {:keys [coor] :as dbg-state} original-form]
  (let [condition (:break/when (meta form))]
    (if condition
      `(let [old-breaks# @*skip-breaks*]
         (when-not ~condition
           (skip-breaks! :deeper ~(vec (butlast coor)) (:code (:msg ~'STATE__)) false))
         (try
           (expand-break ~form ~dbg-state ~original-form)
           (finally (when (not= :all (:mode @*skip-breaks*))
                      (reset! *skip-breaks* old-breaks#)))))
      `(expand-break ~form ~dbg-state ~original-form))))

(defmacro breakpoint-if-interesting
  [form dbg-state original-form]
  (if (uninteresting-form? &env form)
    form
    `(breakpoint ~form ~dbg-state ~original-form)))

(defmacro breakpoint-if-exception
  [form dbg-state original-form]
  `(try ~form
        (catch Throwable ex#
          (let [~'STATE__ (assoc-in ~'STATE__ [:msg :caught-msg] (.getMessage ex#))
                break-result# (expand-break ex# ~dbg-state ~original-form)]
            (if (= ex# break-result#)
              (throw ex#)
              break-result#)))))

(defmacro breakpoint-with-initial-debug-bindings
  [form dbg-state original-form]
  `(with-initial-debug-bindings
     (breakpoint ~form ~dbg-state ~original-form)))

(defmacro breakpoint-if-interesting-with-initial-debug-bindings
  [form dbg-state original-form]
  `(with-initial-debug-bindings
     (breakpoint-if-interesting ~form ~dbg-state ~original-form)))

(defmacro breakpoint-if-exception-with-initial-debug-bindings
  [form dbg-state original-form]
  `(with-initial-debug-bindings
     (breakpoint-if-exception ~form ~dbg-state ~original-form)))

(defn debug-reader
  [form]
  (ins/tag-form (ins/tag-form-recursively form #'breakpoint-if-interesting)
                #'breakpoint-if-interesting-with-initial-debug-bindings))

(defn breakpoint-reader
  [form]
  (ins/tag-form form #'breakpoint-with-initial-debug-bindings true))

(defn debug-on-exception-reader
  [form]
  (ins/tag-form (ins/tag-form-recursively form #'breakpoint-if-exception)
                #'breakpoint-if-exception-with-initial-debug-bindings))

(defn break-on-exception-reader
  [form]
  (ins/tag-form form #'breakpoint-if-exception-with-initial-debug-bindings true))

(defn instrument-and-eval
  [form]
  (let [try-eval (fn [do-locals?]
                   (binding [*tmp-forms* (atom {})
                             *do-locals* do-locals?
                             *debug-msg* {:code (pr-str form)
                                          :file "*eval*"
                                          :line nil
                                          :column nil
                                          :original-ns (str *ns*)}]
                     (eval (ins/instrument-tagged-code form))))]
    (try
      (try-eval true)
      (catch RuntimeException e
        (let [msg (.getMessage ^Throwable (or (.getCause e) e))]
          (cond
            (re-matches #".*Method code too large!.*" (or msg ""))
            (do (println "WARNING: Method code too large. Locals won't be available.")
                (try-eval false))

            (re-matches #".*class clojure.lang.Var\$Unbound cannot be cast.*DynamicClassLoader.*"
                        (or msg ""))
            (throw (ex-info "Cannot debug forms that create new bytecode at runtime (defprotocol, defrecord, deftype, proxy). Define these outside #dbg/#break scope."
                            {:form (pr-str form) :phase "macroexpansion"}
                            e))

            :else (throw e)))))))
