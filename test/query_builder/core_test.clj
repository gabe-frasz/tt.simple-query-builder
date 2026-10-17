(ns query-builder.core-test
  (:require [clojure.test :refer [deftest is]]
            [query-builder.core :as core]
            [query-builder.csv :as csv]))

(def movies
  {:esquema [[:titulo :texto] [:ano :inteiro] [:nota :decimal]]
   :registros [{:titulo "Primeiro" :ano 2020 :nota 8.0M}
               {:titulo "Segundo" :ano 2021 :nota 9.25M}]})

(deftest empty-query-preserves-records-and-order
  (is (= {:estagios [] :terminal nil} (core/consulta)))
  (is (= (core/consulta) (core/analisar " \t ")))
  (is (= (:registros movies) (core/executar (core/consulta) movies))))

(deftest parser-and-builder-share-the-same-ast
  (let [base (core/onde (core/consulta) [:e [:= :genero "drama"] [:>= :nota 8]])
        query (-> base
                  (core/ordenar-por :nota :desc)
                  (core/limitar 1)
                  (core/selecionar [:titulo :nota]))]
    (is (= {:estagios [[:onde [:e [:= :genero "drama"] [:>= :nota 8]]]
                       [:ordenar-por :nota :desc]
                       [:limitar 1]
                       [:selecionar [:titulo :nota]]]
            :terminal nil}
           query))
    (is (= query
           (core/analisar
            "onde genero = \"drama\" e nota >= 8 | ordenar por nota desc | limitar 1 | selecionar titulo, nota"))))
  (is (= (core/onde (core/consulta) [:= :nota 8.0])
         (core/analisar "onde nota = 8.0")))
  (is (= {:estagios [] :terminal nil}
         (core/analisar " \t "))))

(deftest builder-derivations-are-independent
  (let [base (core/onde (core/consulta) [:>= :nota 8])
        first-query (-> base
                        (core/ordenar-por :ano :asc)
                        (core/limitar 1)
                        (core/selecionar [:titulo]))
        second-query (-> base
                         (core/ordenar-por :ano :desc)
                         (core/limitar 2)
                         (core/selecionar [:titulo]))]
    (is (= [{:titulo "Primeiro"}] (core/executar first-query movies)))
    (is (= [{:titulo "Segundo"} {:titulo "Primeiro"}]
           (core/executar second-query movies)))
    (is (= [[:onde [:>= :nota 8]]] (:estagios base)))))

(deftest builder-preserves-finished-query-and-records-continuation
  (let [base (core/selecionar (core/consulta) [:titulo])
        invalid (core/onde base [:= :titulo "Primeiro"])]
    (is (= {:estagios [[:selecionar [:titulo]]] :terminal nil} base))
    (is (seq (:erros invalid)))
    (is (seq (:erros (core/limitar invalid 1)))))
  (let [base (core/analisar "contar")
        invalid (core/ordenar-por base :ano :asc)]
    (is (= {:estagios [] :terminal [:contar]} base))
    (is (seq (:erros invalid))))
  (let [base (core/analisar "agrupar por genero com contar")
        invalid (core/limitar base 1)]
    (is (= {:estagios [] :terminal [:agrupar-por :genero [:contar]]} base))
    (is (seq (:erros invalid))))
  (let [base (core/analisar "soma nota")
        invalid (core/limitar base 1)]
    (is (seq (:erros invalid)))
    (is (seq (:erros (core/limitar invalid 1)))))
  (is (thrown? clojure.lang.ExceptionInfo
               (core/analisar "contar | limitar 1"))))

(deftest commands-and-csv-accept-complementary-conventions
  (let [data (csv/csv->dados
              (str "código:texto;_ano-2:inteiro;valor:decimal\r\n"
                   " x,| (y) ; 2 ; 8.5\r\n"))]
    (is (= [{:código " x,| (y) " :_ano-2 2 :valor 8.5M}]
           (:registros data)))
    (is (= [{:código " x,| (y) "}]
           (core/executar (core/analisar "onde código = \" x,| (y) \" | selecionar código")
                          data)))
    (is (= 0M (core/executar (core/analisar "limitar 0 | soma valor") data)))
    (is (= [{:código " x,| (y) "}]
           (core/executar (core/analisar "  \t onde código = \" x,| (y) \" |\tselecionar código \t")
                          data)))
    (is (= 0.00M (core/executar (core/analisar "limitar 0 | media valor") data)))
    (is (seq (:erros (core/executar (core/limitar (core/consulta) 0.5) data))))))
