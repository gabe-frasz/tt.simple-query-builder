(ns query-builder.parser-test
  (:require [clojure.test :refer [deftest is]]
            [query-builder.core :as core]))

(deftest parser-produces-an-ast-per-element
  (is (= {:estagios [] :terminal nil} (core/analisar "")))
  (is (= {:estagios [[:onde [:= :genero "drama"]]] :terminal nil}
         (core/analisar "onde genero = \"drama\"")))
  (is (= {:estagios [[:ordenar-por :nota :asc]] :terminal nil}
         (core/analisar "ordenar por nota")))
  (is (= {:estagios [[:ordenar-por :nota :desc]] :terminal nil}
         (core/analisar "ordenar por nota desc")))
  (is (= {:estagios [[:limitar 3]] :terminal nil}
         (core/analisar "limitar 3")))
  (is (= {:estagios [[:selecionar [:titulo :ano]]] :terminal nil}
         (core/analisar "selecionar titulo, ano")))
  (is (= {:estagios [] :terminal [:contar]}
         (core/analisar "contar")))
  (is (= {:estagios [] :terminal [:soma :nota]}
         (core/analisar "soma nota")))
  (is (= {:estagios [] :terminal [:media :nota]}
         (core/analisar "media nota")))
  (is (= {:estagios [] :terminal [:agrupar-por :genero [:contar]]}
         (core/analisar "agrupar por genero com contar")))
  (is (= {:estagios [] :terminal [:agrupar-por :genero [:media :nota]]}
         (core/analisar "agrupar por genero com media nota"))))

(deftest parser-applies-precedence-parentheses-and-not
  (is (= {:estagios [[:onde [:ou [:e [:= :genero "drama"] [:>= :nota 8]]
                              [:< :ano 2000]]]]
          :terminal nil}
         (core/analisar "onde genero = \"drama\" e nota >= 8 ou ano < 2000")))
  (is (= {:estagios [[:onde [:nao [:< :ano 2010]]]] :terminal nil}
         (core/analisar "onde nao ano < 2010")))
  (is (= {:estagios [[:onde [:e [:ou [:= :genero "acao"] [:= :genero "suspense"]]
                              [:nao [:< :ano 2010]]]]]
          :terminal nil}
         (core/analisar "onde (genero = \"acao\" ou genero = \"suspense\") e nao ano < 2010"))))

(deftest parser-keeps-pipeline-order
  (is (= {:estagios [[:onde [:= :genero "drama"]]
                     [:ordenar-por :nota :desc]
                     [:limitar 1]
                     [:selecionar [:titulo :nota]]]
          :terminal nil}
         (core/analisar "onde genero = \"drama\" | ordenar por nota desc | limitar 1 | selecionar titulo, nota"))))

(deftest parser-tolerates-whitespace-and-tabs
  (is (= {:estagios [[:onde [:= :codigo " x,| (y) "]]
                     [:selecionar [:codigo]]]
          :terminal nil}
         (core/analisar "  \t onde codigo = \" x,| (y) \" |\tselecionar codigo \t"))))

(deftest parser-rejects-malformed-query
  (is (every?
       (fn [text]
         (try
           (core/analisar text)
           false
           (catch clojure.lang.ExceptionInfo _ true)))
       ["onde ano >" "onde (ano > 2000" "ordenar ano"
        "agrupar por genero" "contar | limitar 2" "contar | limitar 1"
        "selecionar titulo | contar" "onde texto = \"sem fim"
        "onde titulo = \"texto \"interno\"\""
        "onde (ano > 1))"
        "onde ano > 1 desc"])))
