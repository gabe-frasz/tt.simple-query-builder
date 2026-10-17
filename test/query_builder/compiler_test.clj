(ns query-builder.compiler-test
  (:require [clojure.test :refer [deftest is]]
            [query-builder.core :as core]))

(def movies
  {:esquema [[:titulo :texto] [:ano :inteiro] [:nota :decimal]]
   :registros [{:titulo "Primeiro" :ano 2020 :nota 8.0M}
               {:titulo "Segundo" :ano 2021 :nota 9.25M}]})

(deftest filters-precedence-stable-sorting-limit-and-projection
  (let [data (assoc movies :registros
                    [{:titulo "A" :ano 2020 :nota 8M}
                     {:titulo "B" :ano 2021 :nota 9M}
                     {:titulo "C" :ano 2022 :nota 8M}])
        query (core/analisar
                "onde nota = 8 ou nota = 9 e ano < 2022 | ordenar por nota desc | selecionar titulo")]
    (is (= [{:titulo "B"} {:titulo "A"} {:titulo "C"}]
           (core/executar query data)))
    (is (= [{:titulo "A"} {:titulo "C"}]
           (core/executar
            (core/analisar "onde nao nota > 8 | selecionar titulo")
            data)))
    (is (= [{:titulo "A"} {:titulo "C"}]
           (core/executar
            (-> (core/consulta)
                (core/ordenar-por :nota :asc)
                (core/limitar 2)
                (core/selecionar [:titulo]))
            data)))
    (is (= [{:titulo "Segundo" :ano 2021 :nota 9.25M}]
           (vec (core/executar (core/analisar "onde nota > 8.1") movies))))))

(deftest integer-and-decimal-comparisons-are-numeric
  (is (= [{:titulo "Primeiro"} {:titulo "Segundo"}]
         (core/executar (core/analisar "onde ano >= 2020.0 | selecionar titulo")
                        movies)))
  (is (= [{:titulo "Primeiro"}]
         (core/executar (core/analisar "onde ano = 2020.0 | selecionar titulo")
                        movies)))
  (is (= [{:titulo "Segundo"}]
         (core/executar (core/analisar "onde nota >= 9 | selecionar titulo")
                        movies)))
  (is (seq (:erros (core/executar (core/analisar "limitar -1") movies))))
  (is (seq (:erros (core/executar (core/limitar (core/consulta) 0.5) movies))))
  (is (thrown? clojure.lang.ExceptionInfo
               (core/analisar "limitar 1.5")))
  (is (= [] (core/executar (core/analisar "limitar 0") movies))))

(deftest terminals-and-groupings-return-typed-values
  (is (= 2 (core/executar (core/analisar "contar") movies)))
  (is (= 17.25M (core/executar (core/analisar "soma nota") movies)))
  (is (= 8.625M (core/executar (core/analisar "media nota") movies)))
  (is (= [[2020 8.0M] [2021 9.25M]]
         (core/executar (core/analisar "agrupar por ano com media nota") movies)))
  (is (= [[2020 1] [2021 1]]
         (core/executar (core/analisar "agrupar por ano com contar") movies)))
  (is (= [[2020 8.0M] [2021 9.25M]]
         (core/executar (core/analisar "agrupar por ano com soma nota") movies)))
  (is (= [] (core/executar
             (core/analisar "onde ano > 3000 | agrupar por ano com contar")
             movies)))
  (is (= 0M (core/executar
             (core/analisar "onde ano > 3000 | soma nota")
             movies)))
  (is (= 0.0M (core/executar
               (core/analisar "onde ano > 3000 | media nota")
               movies)))
  (is (= 0 (core/executar
            (core/analisar "onde ano > 3000 | soma ano")
            movies)))
  (is (thrown? IllegalArgumentException
               (core/executar {:estagios [] :terminal [:terminal-desconhecido]}
                              movies)))
  (is (seq (:erros (core/executar
                    {:estagios [] :terminal [:agrupar-por :ano [:contar :extra]]}
                    movies))))
  (is (thrown-with-msg?
       IllegalArgumentException #":somar"
       (core/executar {:estagios []
                       :terminal [:agrupar-por :ano [:somar :ano]]}
                      movies))))

(deftest validation-precedes-record-consumption
  (let [data (assoc movies :registros
                    (lazy-seq (throw (ex-info "records were consumed" {}))))
        result (core/executar (core/analisar "onde ausente = 1 | limitar 0") data)]
    (is (seq (:erros result)))
    (is (re-find #"ausente" (first (:erros result)))))
  (let [result (core/executar
                (core/analisar "onde ano = \"2020\"")
                (assoc movies :registros []))]
    (is (seq (:erros result)))
    (is (re-find #"ano" (first (:erros result)))))
  (let [result (core/executar
                (core/analisar "onde ano = 1 ou ausente = 2")
                (assoc movies :registros []))]
    (is (seq (:erros result)))
    (is (re-find #"ausente" (first (:erros result)))))
  (is (thrown-with-msg?
       IllegalArgumentException #":voar"
       (core/executar {:estagios [[:voar 3]] :terminal nil} movies)))
  (is (thrown-with-msg?
       IllegalArgumentException #":aviao"
       (core/executar {:estagios [] :terminal [:aviao]} movies)))
  (is (thrown-with-msg?
       IllegalArgumentException #":dividir"
       (core/executar {:estagios [[:onde [:dividir :ano 2]]] :terminal nil}
                      movies)))
  (is (seq (:erros
            (core/executar {:estagios [[:selecionar [:titulo]]
                                       [:onde [:= :ano 2020]]]
                            :terminal nil}
                           movies)))))

(deftest invalid-queries-are-refused-before-execution
  (is (seq (:erros (core/executar
                    (core/onde (core/selecionar (core/consulta) [:titulo])
                               [:= :titulo "Primeiro"])
                    movies))))
  (is (seq (:erros (core/executar
                    (core/ordenar-por (core/analisar "contar") :ano :asc)
                    movies))))
  (is (seq (:erros (core/executar
                    (core/limitar (core/analisar "agrupar por genero com contar") 1)
                    movies))))
  (is (seq (:erros (core/executar
                    (core/limitar (core/analisar "soma nota") 1)
                    movies))))
  (let [result (core/executar
                {:estagios [[:selecionar [:titulo]]
                            [:onde [:= :ano 2020]]]
                 :terminal nil}
                movies)]
    (is (re-find #"projecao" (first (:erros result)))))
  (is (re-find #"titulo"
               (first (:erros (core/executar
                               (core/analisar "soma titulo") movies))))))
