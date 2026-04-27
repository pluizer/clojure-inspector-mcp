(ns clojure-inspector-mcp.instrument
  (:require
   [clojure.walk :as walk]
   [orchard.meta :as m])
  (:import
   (clojure.lang LineNumberingPushbackReader)))

(def dont-break-forms
  '#{quote catch finally})

(declare instrument)

(defmacro definstrumenter
  [& args]
  (let [[_d name f] (macroexpand `(defn- ~@args))]
    `(def ~name
       (fn [x#] (m/merge-meta (~f x#) (meta x#))))))

(definstrumenter instrument-coll
  [coll]
  (walk/walk instrument identity coll))

(definstrumenter instrument-case-map
  [args]
  (into {} (map (fn [[k [v1 v2]]] [k [v1 (instrument v2)]])
                args)))

(definstrumenter instrument-special-form
  [[name & args :as form]]
  (cons name
        (try
          (condp #(%1 %2) name
            '#{if do recur throw finally try monitor-exit monitor-enter} (instrument-coll args)
            '#{new} (cons (first args) (instrument-coll (rest args)))
            '#{quote & var clojure.core/import*} args
            '#{.} (list* (first args)
                         (let [s (second args)]
                           (if (coll? s)
                             (->> (rest s)
                                  instrument-coll
                                  (concat (cons (first s) '())))
                             s))
                         (instrument-coll (rest (rest args))))
            '#{def} (let [sym (first args)]
                      (list* (m/merge-meta sym
                               (instrument (or (meta sym) {}))
                               {::def-symbol true})
                             (map instrument (rest args))))
            '#{set!} (list (first args)
                           (instrument (second args)))
            '#{loop* let* letfn*} (cons (-> (fn [i x] (if (odd? i) (instrument x) x))
                                            (map-indexed (first args))
                                            vec)
                                        (instrument-coll (rest args)))
            '#{reify* deftype*} (map #(if (seq? %)
                                        (let [[a1 a2 & ar] %]
                                          (m/merge-meta (list* a1 a2 (instrument-coll ar))
                                            (meta %)))
                                        %)
                                     args)
            '#{fn*} (let [[a1 & [a2 & ar :as a1r]] args]
                      (cond
                        (vector? a1)       (cons a1 (instrument-coll a1r))
                        (and (symbol? a1)
                             (vector? a2)) (list* a1 a2 (instrument-coll ar))
                        :else              (map #(if (seq? %)
                                                   (-> (first %)
                                                       (cons (instrument-coll (rest %)))
                                                       (m/merge-meta (meta %)))
                                                   %)
                                                args)))
            '#{catch} `(~@(take 2 args)
                        ~@(instrument-coll (drop 2 args)))
            '#{case*} (let [[a1 a2 a3 a4 a5 & ar] args]
                        `(~a1 ~a2 ~a3 ~(instrument a4) ~(instrument-case-map a5) ~@ar)))
          (catch Exception e
            (binding [*print-length* 4
                      *print-level*  2]
              (println "Failed to instrument" name args
                       ", please file a bug report: " e))
            args))))

(definstrumenter instrument-function-call
  [[name & args :as fncall]]
  (cons name (instrument-coll args)))

(defn- with-break
  [form]
  (let [{extras ::extras
          [_ orig] ::original-form
          bf   ::breakfunction} (meta form)]
    (cond
      (and bf extras)
      (list bf (vary-meta form dissoc ::breakfunction) extras orig)
      (seq? form)
      (let [{extras ::extras
             [_ orig] ::original-form
             bf   ::breakfunction} (meta (first form))
            extras (if (= (last extras) 0)
                     (pop extras)
                     extras)]
        (if (and bf extras)
          (list bf (vary-meta form dissoc ::breakfunction) extras orig)
          form))
      :else form)))

(defn- contains-recur?
  [form]
  (cond
    (seq? form) (case (first form)
                  recur true
                  loop* false
                  fn*   false
                  (some contains-recur? (rest form)))
    (map? form) (some contains-recur? (vals form))
    (vector? form) (some contains-recur? (seq form))
    :else false))

(defn- dont-break?
  [[name :as form]]
  (or (dont-break-forms name)
      (contains-recur? form)))

(defn- instrument-function-like-form
  [[name :as form]]
  (if-not (symbol? name)
    (with-break (instrument-coll form))
    (if (special-symbol? name)
      (if (dont-break? form)
        (instrument-special-form form)
        (with-break (instrument-special-form form)))
      (with-break (instrument-function-call form)))))

(defn- instrument
  [form]
  (condp #(%1 %2) form
    seq? (doall (instrument-function-like-form form))
    symbol? (with-break form)
    coll? (cond-> (doall (instrument-coll form))
            (::do-break (meta form)) (with-break))
    (cond-> form
      (::do-break (meta form)) (with-break))))

(defn walk-indexed
  ([f form] (walk-indexed [] f form))
  ([coor f form]
   (let [map-inner (fn [forms]
                     (map-indexed #(walk-indexed (conj coor %1) f %2)
                                  forms))
         walk-indexed-map (fn [map]
                            (map-indexed (fn [i [k v]]
                                           [(walk-indexed (conj coor (* 2 i)) f k)
                                            (walk-indexed (conj coor (inc (* 2 i))) f v)])
                                         map))
         result (cond
                  (map? form) (if (<= (count form) 8)
                                (into {} (walk-indexed-map form))
                                (try
                                  (into (sorted-map) (walk-indexed-map (into (sorted-map) form)))
                                  (catch Exception _e
                                    form)))
                  (set? form)  form
                  (list? form) (apply list (map-inner form))
                  (instance? clojure.lang.IMapEntry form) (vec (map-inner form))
                  (seq? form)  (doall (map-inner form))
                  (coll? form) (into (empty form) (map-inner form))
                  :else form)]
     (f coor (m/merge-meta result (meta form))))))

(defn coord<
  [x y]
  (if (seq x)
    (if (seq y)
      (let [^int fa (first x)
            ^int fb (first y)]
        (if (= fa fb)
          (recur (rest x) (rest y))
          (< fa fb)))
      true)
    false))

(defn tag-form
  ([form breakfunction]
   (tag-form form breakfunction false))
  ([form breakfunction do-break?]
   (m/merge-meta form {::breakfunction breakfunction}
     (when do-break? {::do-break true}))))

(defn extract-forms-map
  [form]
  (let [m (atom {})]
    (walk-indexed (fn [coor f] (swap! m assoc coor (pr-str f)) f) form)
    @m))

(defn tag-form-recursively
  [form breakfunction]
  (walk-indexed #(tag-form %2 breakfunction) form))

(defn- strip-instrumentation-meta
  [form]
  (walk-indexed
   (fn [_ f]
     (if (instance? clojure.lang.IObj f)
       (let [keys [::original-form ::extras ::breakfunction ::def-symbol]
             f    (if (::def-symbol (meta f))
                    (let [br (::breakfunction (meta f))
                          f1 (m/strip-meta f keys)]
                      (if br
                        (vary-meta f1 assoc :cider/instrumented (name (:name (meta br))))
                        f1))
                    (m/strip-meta f keys))]
         (with-meta f (strip-instrumentation-meta (meta f))))
       f))
   form))

(defn instrument-tagged-code
  [form]
  (-> (walk-indexed (fn [i f] (m/merge-meta f {::extras {:coor i}}))
                    form)
      (m/macroexpand-all ::original-form)
      (instrument)
      (strip-instrumentation-meta)))

(defn list-instrumented-defs
  [ns]
  (let [ns (if (instance? clojure.lang.Namespace ns) ns
               (find-ns (symbol ns)))]
    (->> (ns-interns ns)
         (filter (comp :cider/instrumented meta second))
         (map first))))

(defn- skip-n-lines
  [s lines-to-skip]
  (try
    (let [matcher (re-matcher #"\r?\n" s)]
      (dotimes [_ lines-to-skip] (re-find matcher))
      (.end matcher))
    (catch IllegalStateException _ 0)))

(defn- trim-to-form
  [captured-string start-line start-col form-line form-col]
  (if (and (= start-line form-line) (= start-col form-col))
    captured-string
    (let [lines-to-skip (- form-line start-line)
          final-offset (if (= lines-to-skip 0)
                         (- form-col start-col)
                         (+ (skip-n-lines captured-string lines-to-skip)
                            (dec form-col)))]
      (subs captured-string final-offset))))

(defn comment-trimming-read+string
  [opts, ^LineNumberingPushbackReader reader]
  (let [start-line (.getLineNumber reader)
        start-col (.getColumnNumber reader)]
    (.captureString reader)
    (let [form (read opts reader)
          captured-string (.getString reader)
          {:keys [line column]} (meta form)
          trimmed-string (if (and line column)
                           (trim-to-form captured-string start-line start-col
                                         line column)
                           captured-string)]
      [form trimmed-string])))
