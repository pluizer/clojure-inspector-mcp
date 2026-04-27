(ns clojure-inspector-mcp.core
  (:require
   [clojure-inspector-mcp.debugger :as dbg]
   [clojure-inspector-mcp.instrument :as ins]
   [clojure-inspector-mcp.protocol :as proto]))

(def debug-data-readers
  {'dbg   #'dbg/debug-reader
   'break #'dbg/breakpoint-reader
   'dbg!  #'dbg/debug-on-exception-reader
   'break! #'dbg/break-on-exception-reader})

(defn- read-with-debug-readers
  [code ns-sym]
  (binding [*ns* (find-ns (or ns-sym 'user))
            *data-readers* (merge *data-readers* debug-data-readers)]
    (try
      (when (pos? (count code))
        (read-string {:read-cond :allow} code))
      (catch Exception e
        (throw (ex-info "Failed to read form with debug readers."
                        {:code code :ns ns-sym} e))))))

(defn instrument
  [form]
  (ins/instrument-tagged-code form))

(defn eval-with-debug
  ([form ui] (eval-with-debug form ui 'user))
  ([form ui ns-sym]
   (let [form (if (string? form)
                (read-with-debug-readers form ns-sym)
                form)
         ns-obj (find-ns (or ns-sym 'user))]
     (when-not (satisfies? proto/DebugUI ui)
       (throw (IllegalArgumentException.
               (str "eval-with-debug requires ui to implement DebugUI protocol, got "
                    (pr-str (type ui)) "."))))
     (binding [dbg/*debug-ui* ui
               dbg/*skip-breaks* (atom nil)
               *ns* ns-obj]
       (dbg/instrument-and-eval form)))))

(defmacro dbg
  [form]
  (let [tagged (ins/tag-form
                (ins/tag-form-recursively form
                  #'dbg/breakpoint-if-interesting-with-initial-debug-bindings)
                #'dbg/breakpoint-if-interesting-with-initial-debug-bindings)
        instrumented (ins/instrument-tagged-code tagged)]
    instrumented))

(defmacro break
  [form]
  (let [tagged (ins/tag-form form #'dbg/breakpoint-with-initial-debug-bindings true)
        instrumented (ins/instrument-tagged-code tagged)]
    instrumented))

(defmacro dbg!
  [form]
  (let [tagged (ins/tag-form
                (ins/tag-form-recursively form
                  #'dbg/breakpoint-if-exception)
                #'dbg/breakpoint-if-exception-with-initial-debug-bindings)
        instrumented (ins/instrument-tagged-code tagged)]
    instrumented))

(defmacro break!
  [form]
  (let [tagged (ins/tag-form form #'dbg/breakpoint-if-exception-with-initial-debug-bindings true)
        instrumented (ins/instrument-tagged-code tagged)]
    instrumented))
