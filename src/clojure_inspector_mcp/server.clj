(ns clojure-inspector-mcp.server
  (:require
   [clojure.data.json :as json]
   [clojure-inspector-mcp.tools.core :as tools])
  (:gen-class)
  (:import
   [io.modelcontextprotocol.server.transport StdioServerTransportProvider]
   [io.modelcontextprotocol.server McpServer]
   [io.modelcontextprotocol.spec McpSchema$ServerCapabilities McpSchema$Tool
    McpSchema$CallToolResult McpSchema$TextContent]
   [io.modelcontextprotocol.json McpJsonMapper]
   [reactor.core.publisher Mono]
   [java.util.function BiFunction Consumer]))

(defn- adapt-results
  [results error?]
  (McpSchema$CallToolResult.
   (mapv (fn [r] (McpSchema$TextContent. (str r))) results)
   (boolean error?)))

(defn- tool-call-handler
  [tool-fn]
  (reify BiFunction
    (apply [_ exchange args]
      (Mono/create
       (reify Consumer
         (accept [_ sink]
           (tool-fn exchange args
                    (fn [results error?]
                      (.success sink (adapt-results results error?))))))))))

(defn- build-mcp-tool
  [json-mapper {:keys [name description schema]}]
  (-> (McpSchema$Tool/builder)
      (.name name)
      (.description description)
      (.inputSchema json-mapper (json/write-str schema))
      (.build)))

(defn start
  []
  (let [json-mapper (McpJsonMapper/getDefault)
        transport (StdioServerTransportProvider. json-mapper)
        builder (-> (McpServer/async transport)
                    (.serverInfo "clojure-inspector-mcp" "0.1.0")
                    (.capabilities (-> (McpSchema$ServerCapabilities/builder)
                                       (.tools true)
                                       (.build))))]
    (doseq [tool tools/all-tools]
      (.tool builder (build-mcp-tool json-mapper tool)
             (tool-call-handler (:tool-fn tool))))
    (.build builder)
    (try (Thread/sleep Long/MAX_VALUE)
         (catch InterruptedException _))))

(defn -main
  [& _args]
  (start))
