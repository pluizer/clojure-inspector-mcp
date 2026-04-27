## clojure-inspector-mcp MCP Tools

Everything below describes tools provided by the **`clojure-inspector-mcp`** MCP server.

---

### Debug Tools (`clj_debug_*`)

| Tool | Description |
|------|-------------|
| `clj_debug_eval` | One-shot evaluation with debug instrumentation. Pass `#dbg` forms and optional `:commands` sequence for automated stepping. |
| `clj_debug_session_start` | Start an interactive debug session. Returns session-id + first breakpoint state. |
| `clj_debug_session_step` | Issue a debug command in an active session. Commands: next, in, out, continue, continue_all, eval, inject, locals, inspect, inspect_prompt, stacktrace, trace, quit. |
| `clj_debug_session_end` | Clean up an active debug session. |
| `clj_debug_list_sessions` | List all active debug sessions. |
| `clj_debug_instrument` | Show instrumented form without evaluating (previews the breakpoint-inserted code). |
| `clj_debug_trace` | Evaluate with all intermediate values printed (no pausing). |
| `clj_debug_enlighten` | Visual trace — indented tree of values. Pass PLAIN code (no `#dbg`). |

### Profile Tools (`clj_profile_*`)

| Tool | Description |
|------|-------------|
| `clj_profile_profile_var` | Wrap a single var with timing instrumentation. |
| `clj_profile_unprofile_var` | Restore original function from a profiled var. |
| `clj_profile_profile_ns` | Profile all function vars in a namespace (skips clojure.core, orchard.profile). |
| `clj_profile_unprofile_ns` | Unprofile all vars in a namespace. |
| `clj_profile_summary` | Return timing stats: call count, mean, min, max, median, stddev. |
| `clj_profile_clear` | Clear timing data without removing wrappers. |
| `clj_profile_eval` | One-shot: profile namespace, eval code, return result + timing. Use `:keep` to preserve state for interactive use. Use `:port` for remote nREPL. |

### Trace Tools (`clj_trace_*`)

| Tool | Description |
|------|-------------|
| `clj_trace_trace_var` | Trace a single var — prints call/return with indentation. Refuses unsafe vars (used by tracing infrastructure). |
| `clj_trace_untrace_var` | Restore original function from a traced var. |
| `clj_trace_trace_ns` | Trace all functions in a namespace (skips unsafe vars). |
| `clj_trace_untrace_ns` | Untrace all vars in a namespace. |
| `clj_trace_eval` | One-shot: trace namespace, eval code, return captured trace output + result. |
