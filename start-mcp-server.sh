#!/usr/bin/env bash
cd "$(dirname "$0")" || exit 1
CP=$(clojure -Spath -M:mcp-server 2>/dev/null)
exec java -cp "$CP" clojure.main -m clojure-inspector-mcp.server "$@"
