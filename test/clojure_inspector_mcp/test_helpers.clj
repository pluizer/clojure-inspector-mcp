(ns clojure-inspector-mcp.test-helpers
  (:require
   [clojure-inspector-mcp.tools.core :as tools]))

(defn find-tool
  [name]
  (first (filter #(= name (:name %)) tools/all-tools)))

(defn call-tool
  [tool params]
  (let [result-promise (promise)]
    ((:tool-fn tool) nil params (fn [res error] (deliver result-promise [res error])))
    (let [[res error] @result-promise]
      [(when (coll? res) (first res)) error])))
