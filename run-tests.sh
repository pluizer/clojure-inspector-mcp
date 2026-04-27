#!/usr/bin/env bash
set -euo pipefail
cd "$(dirname "$0")"
clojure -M:test \
  -e "(require 'clojure.test)
      (require 'clojure-inspector-mcp.test-helpers
               'clojure-inspector-mcp.core-test
               'clojure-inspector-mcp.tools-debug-test
               'clojure-inspector-mcp.tools-profile-test
               'clojure-inspector-mcp.tools-trace-test)
      (clojure.test/run-all-tests #\"$TEST_PATTERN\")"
