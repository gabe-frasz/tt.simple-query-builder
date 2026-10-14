(ns consultas.test-runner
  (:require [clojure.test :as test]
            [consultas.core-test]))

(defn -main [& _]
  (let [result (test/run-tests 'consultas.core-test)]
    (when (pos? (+ (:fail result) (:error result)))
      (System/exit 1))
    (shutdown-agents)))
