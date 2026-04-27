(ns clojure-inspector-mcp.enlighten
  (:require
   [clojure-inspector-mcp.debugger :as d]
   [clojure-inspector-mcp.instrument :as ins]
   [clojure-inspector-mcp.protocol :as proto]))

(defn pr-very-short
  [val]
  (binding [*print-length* 3, *print-level* 2]
    (pr-str val)))

(declare enlighten-send)

(defn send-if-local
  [sym extras locals]
  (when (contains? locals sym)
    (->> (locals sym) pr-very-short
         (assoc extras :debug-value)
         (enlighten-send))))

(def ^:dynamic *enlighten-seen*
  (atom #{}))

(defn enlighten-send
  [extras]
  (when-let [ui d/*debug-ui*]
    (let [{:keys [coor debug-value]} extras
          forms @d/*tmp-forms*
          form-text (get forms coor "<enlighten>")]
      (when-not (contains? @*enlighten-seen* coor)
        (swap! *enlighten-seen* conj coor)
        (proto/display-trace ui (count coor) (pr-str form-text) (or debug-value ""))))))



(defn- wrap-function-form
  [[head & args :as form] {:keys [coor]}]
  (let [emit-trace `(enlighten-send (assoc (:msg ~'STATE__) :coor ~coor))
        emit-value `(enlighten-send (assoc (:msg ~'STATE__)
                                           :coor ~coor
                                           :debug-value (pr-very-short ~form)))]
    (case head
      fn* `#(do ~emit-trace (apply ~form %&))
      def (let [[name val] args]
            (if (and (seq? val) (= 'fn* (first val)))
              (list head name
                    `#(do ~emit-trace
                          (let [out# (apply ~val %&)]
                            (enlighten-send (assoc (:msg ~'STATE__)
                                                   :coor ~coor
                                                   :debug-value (pr-very-short out#)))
                            out#)))
              form))
      loop* (list* head (first args) emit-trace (rest args))
      `(let [result# ~form]
         ~emit-value
         result#))))

(defmacro light-form
  [form {:keys [coor] :as extras} original-form]
  (cond
    (symbol? original-form) `(do
                               (send-if-local '~original-form
                                              (assoc (:msg ~'STATE__) :coor ~coor)
                                              ~(d/locals-capturer &env))
                               ~form)
    (seq? form) (wrap-function-form form extras)
    :else form))

(defn light-reader
  [form]
  (ins/tag-form-recursively form #'light-form))

(defn eval-with-enlighten
  [form]
  (let [light-form (light-reader form)
        form-map (ins/extract-forms-map form)
        instrumented (ins/instrument-tagged-code light-form)
        form1 `(d/with-initial-debug-bindings ~instrumented)]
    (binding [d/*tmp-forms* (atom form-map)
              *enlighten-seen* (atom #{})
              d/*skip-breaks* (atom {:mode :trace})]
      (eval form1))))
