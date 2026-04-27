(ns clojure-inspector-mcp.core-test
  (:require
   [clojure.test :as t]
   [clojure-inspector-mcp.core :as sut]
   [clojure-inspector-mcp.protocol :as proto]))

(defn make-test-ui
  [commands]
  (let [cmds (atom commands)]
    (reify
      proto/DebugUI
      (display-break [_ _])
      (read-command [_ _ _]
        (if-let [c (first @cmds)]
          (do (swap! cmds rest) c)
          :continue))
      (display-eval-result [_ _ _])
      (display-stacktrace [_ _])
      (display-inspect [_ _] "")
      (display-trace [_ _ _ _]))))

(t/deftest eval-with-debug-plain-form
  (let [ui (make-test-ui [])
        result (sut/eval-with-debug "(+ 1 2)" ui 'user)]
    (t/is (= 3 result))))

(t/deftest eval-with-debug-dbg-reader
  (let [ui (make-test-ui [:continue])
        result (sut/eval-with-debug "#dbg (+ 1 2)" ui 'user)]
    (t/is (= 3 result))))

(t/deftest eval-with-debug-break-reader
  (let [ui (make-test-ui [:continue])
        result (sut/eval-with-debug "#break (+ 1 2)" ui 'user)]
    (t/is (= 3 result))))

(t/deftest instrument-does-not-evaluate
  (let [instrumented (sut/instrument (read-string "#dbg (+ 1 2)"))]
    (t/is (coll? instrumented))
    (t/is (re-find #"breakpoint" (pr-str instrumented))
          "instrumented form should contain breakpoint function calls")))

(t/deftest error-on-non-ui
  (t/is (thrown-with-msg? IllegalArgumentException #"requires ui to implement"
          (sut/eval-with-debug "(+ 1 2)" :not-a-ui))))
