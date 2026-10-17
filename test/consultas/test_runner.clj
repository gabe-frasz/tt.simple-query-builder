(ns consultas.test-runner
  (:require [clojure.test :as test]
            [consultas.core-test]
            [consultas.sintaxe-test]
            [consultas.compilador-test]
            [consultas.main-test]))

(def ^:private test-namespaces
  ['consultas.core-test
   'consultas.sintaxe-test
   'consultas.compilador-test
   'consultas.main-test])

(defn -main [& _]
  (let [result (apply test/run-tests test-namespaces)]
    (when (pos? (+ (:fail result) (:error result)))
      (System/exit 1))
    (shutdown-agents)))
