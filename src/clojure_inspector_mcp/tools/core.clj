(ns clojure-inspector-mcp.tools.core
  (:require
   [clojure-inspector-mcp.tools.debug :as debug-tools]
   [clojure-inspector-mcp.tools.profile :as profile-tools]
   [clojure-inspector-mcp.tools.trace :as trace-tools]))

(def all-tools
  (vec (concat debug-tools/tools
               profile-tools/tools
               trace-tools/tools)))
