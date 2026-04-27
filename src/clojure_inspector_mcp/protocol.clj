(ns clojure-inspector-mcp.protocol)

(defprotocol DebugUI
  (display-break
    [this dbg-state]
    "Called when a breakpoint is hit.
     dbg-state keys: :coor, :debug-value, :locals, :code, :original-ns,
     :file, :line, :column, :forms")
  (read-command
    [this dbg-state available-commands]
    "Blocking call that must return a command keyword or command map.
     Commands: :next, :continue, :continue-all, :in, :out, :here,
     :locals, :inspect, :inspect-prompt, :eval, :inject, :stacktrace,
     :trace, :quit
     Command map: {:response <cmd> :code <expr> :coord <vec> :force? <bool>}")
  (display-eval-result
    [this expr result]
    "Called after :eval command evaluates an expression.")
  (display-stacktrace
    [this trace]
    "Called after :stacktrace command.")
  (display-inspect
    [this value]
    "Called after :inspect or :inspect-prompt. Returns display string.")
  (display-trace
    [this depth form-string value-string]
    "Called in trace mode for each intermediate value."))
