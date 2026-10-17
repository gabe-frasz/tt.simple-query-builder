(ns consultas.core-test
  (:require [clojure.test :refer [deftest is]]
            [clojure.string :as str]
            [consultas.core :as core]
            [consultas.main :as main]))

(def movies
  {:esquema [[:titulo :texto] [:ano :inteiro] [:nota :decimal]]
   :registros [{:titulo "Primeiro" :ano 2020 :nota 8.0M}
               {:titulo "Segundo" :ano 2021 :nota 9.25M}]})

(defn- battery-command? [text]
  (or (= "EXIT" text)
      (str/starts-with? text "QUERY")
      (str/starts-with? text "query")
      (str/starts-with? text "COMANDO_INEXISTENTE")))

(defn- append-case [cases case]
  (cond-> cases case (conj case)))

(defn- append-answer [case answer]
  (update case :answers conj
          (if (str/starts-with? answer "ERRO") "ERRO" answer)))

(defn- parse-battery [content]
  (loop [lines (seq (str/split-lines content))
         cases []
         case nil]
    (if-not lines
      (append-case cases case)
      (let [line (first lines)
            text (str/trim line)
            separator (.indexOf ^String line "->")
            before (if (neg? separator) text
                       (str/trim (subs line 0 separator)))
            after (if (neg? separator) nil
                      (str/trim (subs line (+ separator 2))))
            next-line (some-> (second lines) str/trim)]
        (cond
          (and (empty? text) (= next-line "-> ERRO (linha em branco)"))
          (recur (next lines)
                 (append-case cases case)
                 {:command "" :answers []})

          (empty? text)
          (recur (next lines) (append-case cases case) nil)

          (str/starts-with? text "#")
          (recur (next lines) cases case)

          (and (not (neg? separator)) (battery-command? before))
          (recur (next lines)
                 (append-case cases case)
                 (append-answer {:command before :answers []} after))

          (and (neg? separator) (battery-command? text))
          (recur (next lines)
                 (append-case cases case)
                 {:command text :answers []})

          (and (not (neg? separator)) (empty? before) case)
          (recur (next lines) cases (append-answer case after))

          case
          (recur (next lines) cases (append-answer case text))

          :else
          (recur (next lines) cases nil))))))

(defn- run-terminal [args input]
  (let [process (.start
                 (doto (ProcessBuilder. args)
                   (.directory (java.io.File. "."))
                   (.redirectErrorStream true)))
        read-output (future (slurp (.getInputStream process)))]
    (with-open [output (.getOutputStream process)]
      (.write output (.getBytes input java.nio.charset.StandardCharsets/UTF_8)))
    {:output @read-output :exit-code (.waitFor process)}))

(defn- terminal-blocks [output]
  (let [parts (rest (str/split output #"> " -1))]
    (->> parts
         (take (count (filter #(str/starts-with? % ">")
                              (str/split-lines output))))
         (map str/trim-newline))))

(deftest empty-query-preserves-records-and-order
  (is (= {:estagios [] :terminal nil} (core/consulta)))
  (is (= (core/consulta) (core/analisar " \t ")))
  (is (= (:registros movies) (core/executar (core/consulta) movies))))

(deftest csv-derives-schema-and-preserves-text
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
            data)))))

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

(deftest builder-preserves-finished-query-and-records-continuation
  (let [base (core/selecionar (core/consulta) [:titulo])
        invalid (core/onde base [:= :titulo "Primeiro"])]
    (is (= {:estagios [[:selecionar [:titulo]]] :terminal nil} base))
    (is (seq (:erros invalid)))
    (is (seq (:erros (core/limitar invalid 1))))
    (is (seq (:erros (core/executar invalid movies)))))
  (let [base (core/analisar "contar")
        invalid (core/ordenar-por base :ano :asc)]
    (is (= {:estagios [] :terminal [:contar]} base))
    (is (seq (:erros invalid)))
    (is (seq (:erros (core/executar invalid movies)))))
  (let [base (core/analisar "agrupar por genero com contar")
        invalid (core/limitar base 1)]
    (is (= {:estagios [] :terminal [:agrupar-por :genero [:contar]]} base))
    (is (seq (:erros invalid)))
    (is (seq (:erros (core/executar invalid movies)))))
  (let [base (core/analisar "soma nota")
        invalid (core/limitar base 1)]
    (is (seq (:erros invalid)))
    (is (seq (:erros (core/limitar invalid 1))))
    (is (seq (:erros (core/executar invalid movies)))))
  (let [result (core/executar
                {:estagios [[:selecionar [:titulo]]
                            [:onde [:= :ano 2020]]]
                 :terminal nil}
                movies)]
    (is (re-find #"projecao" (first (:erros result)))))
  (is (thrown? clojure.lang.ExceptionInfo
               (core/analisar "contar | limitar 1")))
  (is (re-find #"titulo"
               (first (:erros (core/executar
                               (core/analisar "soma titulo") movies))))))

(deftest terminal-prints-errors-and-continues-in-the-same-session
  (let [output (with-out-str
                 (with-in-str "QUERY onde diretor = \"x\"\nQUERY media nota\nEXIT\n"
                   (main/-main "dados/filmes.csv")))]
    (is (re-find #"ERRO:.*diretor" output))
    (is (re-find #"8\.00" output))
    (is (.startsWith output "> "))))

(deftest full-query-battery-in-the-terminal
  (let [cases (parse-battery (slurp "casos_teste_ep02.txt"))
        commands (map :command cases)
        input (str (str/join "\n" commands) "\n")
        {:keys [output exit-code]} (run-terminal
                                    ["clojure" "-M:run" "dados/filmes.csv"]
                                    input)
        blocks (vec (terminal-blocks output))]
    (is (zero? exit-code))
    (is (= (count cases) (count blocks)))
    (is (every?
         (fn [[{:keys [command answers]} current]]
           (or (empty? answers)
               (= "EXIT" command)
               (if (= ["ERRO"] answers)
                 (.startsWith current "ERRO:")
                 (= (str/join "\n" answers) current))))
         (map vector cases blocks)))
    (is (re-find #"ERRO:.*diretor" output))
    (is (re-find #"ERRO:.*pais" output))
    (is (re-find #"ERRO:.*ano" output))
    (is (re-find #"ERRO: linha em branco" output))
    (is (re-find #"ERRO: comando desconhecido" output))))

(deftest commands-and-csv-accept-complementary-conventions
  (let [data (core/csv->dados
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

(deftest parser-rejects-malformed-query
  (is (every?
       (fn [text]
         (try
           (core/analisar text)
           false
           (catch clojure.lang.ExceptionInfo _ true)))
       ["onde ano >" "onde (ano > 2000" "ordenar ano"
        "agrupar por genero" "contar | limitar 2"
        "selecionar titulo | contar" "onde texto = \"sem fim"
        "onde titulo = \"texto \"interno\"\""
        "onde (ano > 1))"
        "onde ano > 1 desc"])))

(deftest csv-rejects-malformed-files
  (is (every?
       (fn [text]
         (try
           (core/csv->dados text)
           false
           (catch clojure.lang.ExceptionInfo _ true)))
       ["nome:texto;nome:inteiro\na;1"
        "nome:texto;ano:inteiro\na;nao-numero"
        "nome:texto\na\n\nb"
        "nome:texto;\na;1"
        "nome:texto;ano:inteiro\na;1;extra"
        "nome:texto;ano:decimal\na;NaN"
        "nome:texto;ano:desconhecido\na;1"])))

(deftest invalid-initialization-does-not-open-the-terminal
  (let [{:keys [output exit-code]}
        (run-terminal
         ["clojure" "-M:run"
          (str "/tmp/query-builder-inexistente-"
               (java.util.UUID/randomUUID) ".csv")]
         "EXIT\n")]
    (is (= 1 exit-code))
    (is (.startsWith output "ERRO:"))
    (is (= 1 (count (str/split-lines output))))
    (is (not (re-find #"> " output))))
  (let [malformed-csv (str "/tmp/query-builder-malformado-"
                           (java.util.UUID/randomUUID) ".csv")]
    (spit malformed-csv "nome:texto\na\n\nb")
    (let [{:keys [output exit-code]}
          (run-terminal ["clojure" "-M:run" malformed-csv] "")]
      (.delete (java.io.File. malformed-csv))
      (is (= 1 exit-code))
      (is (.startsWith output "ERRO:"))
      (is (= 1 (count (str/split-lines output))))
      (is (not (re-find #"> " output)))))
  (let [{:keys [output exit-code]}
        (run-terminal ["clojure" "-M:run" "dados/filmes.csv"] "EXIT\n")]
    (is (zero? exit-code))
    (is (= 1 (count (re-seq #"> " output)))))
  (is (= []
         (:registros (core/csv->dados
                      "nome:texto;ano:inteiro\r\n"))))
  (is (= [{:nome "um" :ano 1}]
         (:registros (core/csv->dados "nome:texto;ano:inteiro\num;1"))))
  (let [result (core/executar
                (core/analisar "onde nota > 8.1") movies)]
    (is (= [{:titulo "Segundo" :ano 2021 :nota 9.25M}]
           (vec result)))))
