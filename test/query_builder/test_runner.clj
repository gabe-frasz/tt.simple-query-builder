(ns query-builder.test-runner
  (:require [clojure.test :as test]
            [query-builder.core-test]
            [query-builder.csv-test]
            [query-builder.parser-test]
            [query-builder.compiler-test]
            [query-builder.cli-test]))

(def ^:private test-namespaces
  ['query-builder.core-test
   'query-builder.csv-test
   'query-builder.parser-test
   'query-builder.compiler-test
   'query-builder.cli-test])

(defn -main [& _]
  (let [result (apply test/run-tests test-namespaces)]
    (when (pos? (+ (:fail result) (:error result)))
      (System/exit 1))
    (shutdown-agents)))
