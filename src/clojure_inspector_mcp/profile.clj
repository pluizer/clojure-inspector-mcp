(ns clojure-inspector-mcp.profile
  (:require
   [orchard.profile :as prof]))

(defn profile-var
  [v]
  (prof/profile-var v))

(defn unprofile-var
  [v]
  (prof/unprofile-var v))

(defn profile-ns
  [ns-sym]
  (prof/profile-ns ns-sym))

(defn unprofile-ns
  [ns-sym]
  (prof/unprofile-ns ns-sym))

(defn unprofile-all
  []
  (prof/unprofile-all))

(defn force-cleanup!
  []
  (try (prof/unprofile-all) (catch Exception _))
  (doseq [ns-sym (all-ns)
          :when (not ('#{clojure.core orchard.profile} (.-name ns-sym)))]
    (doseq [[sym v] (ns-interns ns-sym)]
      (try
        (when-let [orig (:orchard.profile/original (meta v))]
          (alter-var-root v (constantly orig))
          (alter-meta! v dissoc :orchard.profile/original))
        (catch Exception _)))))

(defn summary
  []
  (prof/summary))

(defn summary-formatted
  []
  (prof/summary-for-inspector))

(defn clear
  []
  (prof/clear))

(defn profilable?
  [v]
  (prof/profilable? v))

(defn profiled?
  [v]
  (prof/profiled? v))

(defn profiled-vars
  []
  @@#'prof/profiled-vars)

(defn profiled-nses
  []
  @@#'prof/profiled-nses)
