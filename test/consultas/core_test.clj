(ns consultas.core-test
  (:require [clojure.test :refer [deftest is]]
            [clojure.string :as str]
            [consultas.core :as core]
            [consultas.main :as main]))

(def filmes
  {:esquema [[:titulo :texto] [:ano :inteiro] [:nota :decimal]]
   :registros [{:titulo "Primeiro" :ano 2020 :nota 8.0M}
               {:titulo "Segundo" :ano 2021 :nota 9.25M}]})

(defn- comando-de-bateria? [texto]
  (or (= "EXIT" texto)
      (str/starts-with? texto "QUERY")
      (str/starts-with? texto "query")
      (str/starts-with? texto "COMANDO_INEXISTENTE")))

(defn- anexar-caso [casos caso]
  (cond-> casos caso (conj caso)))

(defn- anexar-resposta [caso resposta]
  (update caso :respostas conj
          (if (str/starts-with? resposta "ERRO") "ERRO" resposta)))

(defn- analisar-bateria [conteudo]
  (loop [linhas (seq (str/split-lines conteudo))
         casos []
         caso nil]
    (if-not linhas
      (anexar-caso casos caso)
      (let [linha (first linhas)
            texto (str/trim linha)
            separador (.indexOf ^String linha "->")
            antes (if (neg? separador) texto
                      (str/trim (subs linha 0 separador)))
            depois (if (neg? separador) nil
                       (str/trim (subs linha (+ separador 2))))
            proxima (some-> (second linhas) str/trim)]
        (cond
          (and (empty? texto) (= proxima "-> ERRO (linha em branco)"))
          (recur (next linhas)
                 (anexar-caso casos caso)
                 {:comando "" :respostas []})

          (empty? texto)
          (recur (next linhas) (anexar-caso casos caso) nil)

          (str/starts-with? texto "#")
          (recur (next linhas) casos caso)

          (and (not (neg? separador)) (comando-de-bateria? antes))
          (recur (next linhas)
                 (anexar-caso casos caso)
                 (anexar-resposta {:comando antes :respostas []} depois))

          (and (neg? separador) (comando-de-bateria? texto))
          (recur (next linhas)
                 (anexar-caso casos caso)
                 {:comando texto :respostas []})

          (and (not (neg? separador)) (empty? antes) caso)
          (recur (next linhas) casos (anexar-resposta caso depois))

          caso
          (recur (next linhas) casos (anexar-resposta caso texto))

          :else
          (recur (next linhas) casos nil))))))

(defn- executar-terminal [argumentos entrada]
  (let [processo (.start
                  (doto (ProcessBuilder. argumentos)
                    (.directory (java.io.File. "."))
                    (.redirectErrorStream true)))]
    (with-open [saida (.getOutputStream processo)]
      (.write saida (.getBytes entrada java.nio.charset.StandardCharsets/UTF_8)))
    (let [saida (slurp (.getInputStream processo))]
      {:saida saida :codigo (.waitFor processo)})))

(defn- blocos-do-terminal [saida]
  (let [partes (rest (str/split saida #"> " -1))]
    (->> partes
         (take (count (filter #(str/starts-with? % ">")
                              (str/split-lines saida))))
         (map str/trim-newline))))

(deftest consulta-vazia-preserva-registros-e-ordem
  (is (= {:estagios [] :terminal nil} (core/consulta)))
  (is (= (core/consulta) (core/analisar " \t ")))
  (is (= (:registros filmes) (core/executar (core/consulta) filmes))))

(deftest csv-deriva-esquema-e-preserva-texto
  (is (= {:esquema [[:nome :texto] [:ano :inteiro] [:nota :decimal]]
          :registros [{:nome "  Filme  " :ano 2024 :nota 8.60M}]}
          (core/csv->dados
           (str "nome:texto;ano:inteiro;nota:decimal\r\n"
                "  Filme  ; 2024 ; 8.6\r\n")))))
  (is (= 123.0M (get-in (core/csv->dados
                         "chave:inteiro;valor:decimal\n123;1.23e2")
                     [:registros 0 :valor])))
  (is (= 0.1234567890123456789M
         (get-in (core/csv->dados
                  "valor:decimal\n0.1234567890123456789")
                 [:registros 0 :valor])))

(deftest parser-e-builder-compartilham-a-mesma-ast
  (let [base (core/onde (core/consulta) [:e [:= :genero "drama"] [:>= :nota 8]])
        consulta (-> base
                     (core/ordenar-por :nota :desc)
                     (core/limitar 1)
                     (core/selecionar [:titulo :nota]))]
    (is (= {:estagios [[:onde [:e [:= :genero "drama"] [:>= :nota 8]]]
                       [:ordenar-por :nota :desc]
                       [:limitar 1]
                       [:selecionar [:titulo :nota]]]
            :terminal nil}
           consulta))
    (is (= consulta
            (core/analisar
              "onde genero = \"drama\" e nota >= 8 | ordenar por nota desc | limitar 1 | selecionar titulo, nota"))))
  (is (= (core/onde (core/consulta) [:= :nota 8.0])
         (core/analisar "onde nota = 8.0")))
  (is (= {:estagios [] :terminal nil}
         (core/analisar " \t "))))

(deftest filtros-precedencia-ordenacao-estavel-limite-e-projecao
  (let [dados (assoc filmes :registros
                     [{:titulo "A" :ano 2020 :nota 8M}
                      {:titulo "B" :ano 2021 :nota 9M}
                      {:titulo "C" :ano 2022 :nota 8M}])
        consulta (core/analisar
                  "onde nota = 8 ou nota = 9 e ano < 2022 | ordenar por nota desc | selecionar titulo")]
    (is (= [{:titulo "B"} {:titulo "A"} {:titulo "C"}]
           (core/executar consulta dados)))
    (is (= [{:titulo "A"} {:titulo "C"}]
           (core/executar
            (core/analisar "onde nao nota > 8 | selecionar titulo")
            dados)))
    (is (= [{:titulo "A"} {:titulo "C"}]
           (core/executar
            (-> (core/consulta)
                (core/ordenar-por :nota :asc)
                (core/limitar 2)
                (core/selecionar [:titulo]))
             dados)))))

(deftest derivacoes-do-builder-sao-independentes
  (let [base (core/onde (core/consulta) [:>= :nota 8])
        primeiro (-> base
                     (core/ordenar-por :ano :asc)
                     (core/limitar 1)
                     (core/selecionar [:titulo]))
        segundo (-> base
                    (core/ordenar-por :ano :desc)
                    (core/limitar 2)
                    (core/selecionar [:titulo]))]
    (is (= [{:titulo "Primeiro"}] (core/executar primeiro filmes)))
    (is (= [{:titulo "Segundo"} {:titulo "Primeiro"}]
           (core/executar segundo filmes)))
    (is (= [[:onde [:>= :nota 8]]] (:estagios base)))))

(deftest comparacoes-entre-inteiro-e-decimal-sao-numericas
  (is (= [{:titulo "Primeiro"} {:titulo "Segundo"}]
         (core/executar (core/analisar "onde ano >= 2020.0 | selecionar titulo")
                        filmes)))
  (is (= [{:titulo "Primeiro"}]
         (core/executar (core/analisar "onde ano = 2020.0 | selecionar titulo")
                        filmes)))
  (is (= [{:titulo "Segundo"}]
         (core/executar (core/analisar "onde nota >= 9 | selecionar titulo")
                        filmes)))
  (is (seq (:erros (core/executar (core/analisar "limitar -1") filmes))))
  (is (seq (:erros (core/executar (core/limitar (core/consulta) 0.5) filmes))))
  (is (thrown? clojure.lang.ExceptionInfo
               (core/analisar "limitar 1.5")))
  (is (= [] (core/executar (core/analisar "limitar 0") filmes))))

(deftest terminais-e-agrupamentos-devolvem-valores-tipados
  (is (= 2 (core/executar (core/analisar "contar") filmes)))
  (is (= 17.25M (core/executar (core/analisar "soma nota") filmes)))
  (is (= 8.625M (core/executar (core/analisar "media nota") filmes)))
  (is (= [[2020 8.0M] [2021 9.25M]]
         (core/executar (core/analisar "agrupar por ano com media nota") filmes)))
  (is (= [[2020 1] [2021 1]]
         (core/executar (core/analisar "agrupar por ano com contar") filmes)))
  (is (= [[2020 8.0M] [2021 9.25M]]
         (core/executar (core/analisar "agrupar por ano com soma nota") filmes)))
  (is (= [] (core/executar
             (core/analisar "onde ano > 3000 | agrupar por ano com contar")
             filmes)))
  (is (= 0M (core/executar
             (core/analisar "onde ano > 3000 | soma nota")
             filmes)))
  (is (= 0.0M (core/executar
               (core/analisar "onde ano > 3000 | media nota")
               filmes)))
  (is (= 0 (core/executar
            (core/analisar "onde ano > 3000 | soma ano")
            filmes)))
  (is (thrown? IllegalArgumentException
               (core/executar {:estagios [] :terminal [:terminal-desconhecido]}
                              filmes)))
  (is (seq (:erros (core/executar
                    {:estagios [] :terminal [:agrupar-por :ano [:contar :extra]]}
                    filmes))))
  (is (thrown-with-msg?
       IllegalArgumentException #":somar"
       (core/executar {:estagios []
                       :terminal [:agrupar-por :ano [:somar :ano]]}
                      filmes))))

(deftest validacao-antecede-o-consumo-de-registros
  (let [dados (assoc filmes :registros
                     (lazy-seq (throw (ex-info "registros foram consumidos" {}))))
        resultado (core/executar (core/analisar "onde ausente = 1 | limitar 0") dados)]
    (is (seq (:erros resultado)))
    (is (re-find #"ausente" (first (:erros resultado)))))
  (let [resultado (core/executar
                   (core/analisar "onde ano = \"2020\"")
                   (assoc filmes :registros []))]
    (is (seq (:erros resultado)))
    (is (re-find #"ano" (first (:erros resultado)))))
  (let [resultado (core/executar
                   (core/analisar "onde ano = 1 ou ausente = 2")
                   (assoc filmes :registros []))]
    (is (seq (:erros resultado)))
    (is (re-find #"ausente" (first (:erros resultado)))))
  (is (thrown-with-msg?
       IllegalArgumentException #":voar"
       (core/executar {:estagios [[:voar 3]] :terminal nil} filmes)))
  (is (thrown-with-msg?
       IllegalArgumentException #":aviao"
       (core/executar {:estagios [] :terminal [:aviao]} filmes)))
  (is (thrown-with-msg?
       IllegalArgumentException #":dividir"
       (core/executar {:estagios [[:onde [:dividir :ano 2]]] :terminal nil}
                      filmes)))
  (is (seq (:erros
             (core/executar {:estagios [[:selecionar [:titulo]]
                                        [:onde [:= :ano 2020]]]
                             :terminal nil}
                            filmes)))))

(deftest builder-preserva-consulta-finalizada-e-registra-continuacao
  (let [base (core/selecionar (core/consulta) [:titulo])
        invalida (core/onde base [:= :titulo "Primeiro"])]
    (is (= {:estagios [[:selecionar [:titulo]]] :terminal nil} base))
    (is (seq (:erros invalida)))
    (is (seq (:erros (core/limitar invalida 1))))
    (is (seq (:erros (core/executar invalida filmes)))))
  (let [base (core/analisar "contar")
        invalida (core/ordenar-por base :ano :asc)]
    (is (= {:estagios [] :terminal [:contar]} base))
    (is (seq (:erros invalida)))
    (is (seq (:erros (core/executar invalida filmes)))))
  (let [base (core/analisar "agrupar por genero com contar")
        invalida (core/limitar base 1)]
    (is (= {:estagios [] :terminal [:agrupar-por :genero [:contar]]} base))
    (is (seq (:erros invalida)))
    (is (seq (:erros (core/executar invalida filmes)))))
  (let [base (core/analisar "soma nota")
        invalida (core/limitar base 1)]
    (is (seq (:erros invalida)))
    (is (seq (:erros (core/limitar invalida 1))))
    (is (seq (:erros (core/executar invalida filmes)))))
  (let [resultado (core/executar
                   {:estagios [[:selecionar [:titulo]]
                               [:onde [:= :ano 2020]]]
                    :terminal nil}
                   filmes)]
    (is (re-find #"projecao" (first (:erros resultado)))))
  (is (thrown? clojure.lang.ExceptionInfo
               (core/analisar "contar | limitar 1")))
  (is (re-find #"titulo"
               (first (:erros (core/executar
                               (core/analisar "soma titulo") filmes))))))

(deftest terminal-imprime-erros-e-continua-na-mesma-sessao
  (let [saida (with-out-str
                (with-in-str "QUERY onde diretor = \"x\"\nQUERY media nota\nEXIT\n"
                  (main/-main "dados/filmes.csv")))]
    (is (re-find #"ERRO:.*diretor" saida))
    (is (re-find #"8\.00" saida))
    (is (.startsWith saida "> "))))

(deftest bateria-completa-de-consultas-no-terminal
  (let [casos (analisar-bateria (slurp "casos_teste_ep02.txt"))
        comandos (map :comando casos)
        entrada (str (str/join "\n" comandos) "\n")
        {:keys [saida codigo]} (executar-terminal
                                ["clojure" "-M:run" "dados/filmes.csv"]
                                entrada)
        blocos (vec (blocos-do-terminal saida))]
    (is (zero? codigo))
    (is (= (count casos) (count blocos)))
    (is (every? true?
                (map (fn [{:keys [comando respostas]} atual]
                        (or (empty? respostas)
                            (= "EXIT" comando)
                           (if (= ["ERRO"] respostas)
                             (.startsWith atual "ERRO:")
                             (= (str/join "\n" respostas) atual))))
                     casos
                     blocos)))
    (is (re-find #"ERRO:.*diretor" saida))
    (is (re-find #"ERRO:.*pais" saida))
    (is (re-find #"ERRO:.*ano" saida))
    (is (re-find #"ERRO: linha em branco" saida))
    (is (re-find #"ERRO: comando desconhecido" saida))))

(deftest comandos-e-csv-aceitam-as-convencoes-complementares
  (let [dados (core/csv->dados
               (str "código:texto;_ano-2:inteiro;valor:decimal\r\n"
                    " x,| (y) ; 2 ; 8.5\r\n"))]
    (is (= [{:código " x,| (y) " :_ano-2 2 :valor 8.5M}]
           (:registros dados)))
    (is (= [{:código " x,| (y) "}]
           (core/executar (core/analisar "onde código = \" x,| (y) \" | selecionar código")
                          dados)))
    (is (= 0M (core/executar (core/analisar "limitar 0 | soma valor") dados)))
    (is (= [{:código " x,| (y) "}]
           (core/executar (core/analisar "  \t onde código = \" x,| (y) \" |\tselecionar código \t")
                          dados)))
    (is (= 0.00M (core/executar (core/analisar "limitar 0 | media valor") dados)))
    (is (seq (:erros (core/executar (core/limitar (core/consulta) 0.5) dados))))))

(deftest parser-recusa-consulta-malformada
  (is (every? true?
              (map (fn [texto]
                     (try
                       (core/analisar texto)
                       false
                       (catch clojure.lang.ExceptionInfo _ true)))
                    ["onde ano >" "onde (ano > 2000" "ordenar ano"
                     "agrupar por genero" "contar | limitar 2"
                     "selecionar titulo | contar" "onde texto = \"sem fim"
                      "onde titulo = \"texto \"interno\"\""
                      "onde (ano > 1))"
                      "onde ano > 1 desc"]))))

(deftest csv-recusa-arquivos-malformados
  (is (every? true?
              (map (fn [texto]
                     (try
                       (core/csv->dados texto)
                       false
                       (catch clojure.lang.ExceptionInfo _ true)))
                   ["nome:texto;nome:inteiro\na;1"
                     "nome:texto;ano:inteiro\na;nao-numero"
                     "nome:texto\na\n\nb"
                     "nome:texto;\na;1"
                     "nome:texto;ano:inteiro\na;1;extra"
                     "nome:texto;ano:decimal\na;NaN"
                     "nome:texto;ano:desconhecido\na;1"]))))

(deftest inicializacao-invalida-nao-abre-o-terminal
  (let [{:keys [saida codigo]}
        (executar-terminal
         ["clojure" "-M:run"
          (str "/tmp/query-builder-inexistente-"
               (java.util.UUID/randomUUID) ".csv")]
         "EXIT\n")]
    (is (= 1 codigo))
    (is (.startsWith saida "ERRO:"))
    (is (= 1 (count (str/split-lines saida))))
    (is (not (re-find #"> " saida))))
  (let [csv-malformado (str "/tmp/query-builder-malformado-"
                            (java.util.UUID/randomUUID) ".csv")]
    (spit csv-malformado "nome:texto\na\n\nb")
    (let [{:keys [saida codigo]}
          (executar-terminal ["clojure" "-M:run" csv-malformado] "")]
      (.delete (java.io.File. csv-malformado))
      (is (= 1 codigo))
      (is (.startsWith saida "ERRO:"))
      (is (= 1 (count (str/split-lines saida))))
      (is (not (re-find #"> " saida)))))
  (let [{:keys [saida codigo]}
        (executar-terminal ["clojure" "-M:run" "dados/filmes.csv"] "EXIT\n")]
    (is (zero? codigo))
    (is (= 1 (count (re-seq #"> " saida)))))
  (is (= []
         (:registros (core/csv->dados
                      "nome:texto;ano:inteiro\r\n"))))
  (is (= [{:nome "um" :ano 1}]
         (:registros (core/csv->dados "nome:texto;ano:inteiro\num;1"))))
  (let [resultado (core/executar
                   (core/analisar "onde nota > 8.1") filmes)]
    (is (= [{:titulo "Segundo" :ano 2021 :nota 9.25M}]
           (vec resultado)))))
