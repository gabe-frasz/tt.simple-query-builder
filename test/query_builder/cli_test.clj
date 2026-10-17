(ns query-builder.cli-test
  (:require [clojure.test :refer [deftest is testing use-fixtures]]
            [clojure.string :as str]
            [query-builder.cli :as cli]))

(def ^:private films-csv
  (str "titulo:texto;ano:inteiro;genero:texto;nota:decimal;duracao:inteiro\n"
       "Cidade de Deus;2002;drama;8.6;130\n"
       "Central do Brasil;1998;drama;8.0;113\n"
       "O Auto da Compadecida;2000;comedia;8.6;104\n"
       "Tropa de Elite;2007;acao;8.0;115\n"
       "Bacurau;2019;suspense;7.4;131\n"
       "Que Horas Ela Volta;2015;drama;7.7;112\n"
       "Aquarius;2016;drama;7.5;145\n"
       "Ainda Estou Aqui;2024;drama;8.2;137"))

(def ^:private battery-cases
  [["QUERY contar" "8"]
   ["QUERY" (str "Cidade de Deus; 2002; drama; 8.60; 130\n"
                 "Central do Brasil; 1998; drama; 8.00; 113\n"
                 "O Auto da Compadecida; 2000; comedia; 8.60; 104\n"
                 "Tropa de Elite; 2007; acao; 8.00; 115\n"
                 "Bacurau; 2019; suspense; 7.40; 131\n"
                 "Que Horas Ela Volta; 2015; drama; 7.70; 112\n"
                 "Aquarius; 2016; drama; 7.50; 145\n"
                 "Ainda Estou Aqui; 2024; drama; 8.20; 137")]
   ["QUERY limitar 3 | selecionar titulo"
    (str "Cidade de Deus\n"
         "Central do Brasil\n"
         "O Auto da Compadecida")]
   ["QUERY onde titulo = \"Aquarius\"" "Aquarius; 2016; drama; 7.50; 145"]
   ["QUERY onde titulo = \"Cidade de Deus\" | selecionar ano, titulo"
    "2002; Cidade de Deus"]
   ["QUERY ordenar por ano | limitar 3 | selecionar titulo, ano"
    (str "Central do Brasil; 1998\n"
         "O Auto da Compadecida; 2000\n"
         "Cidade de Deus; 2002")]
   ["QUERY ordenar por nota desc | selecionar titulo, nota"
    (str "Cidade de Deus; 8.60\n"
         "O Auto da Compadecida; 8.60\n"
         "Ainda Estou Aqui; 8.20\n"
         "Central do Brasil; 8.00\n"
         "Tropa de Elite; 8.00\n"
         "Que Horas Ela Volta; 7.70\n"
         "Aquarius; 7.50\n"
         "Bacurau; 7.40")]
   ["QUERY ordenar por nota | selecionar titulo, nota"
    (str "Bacurau; 7.40\n"
         "Aquarius; 7.50\n"
         "Que Horas Ela Volta; 7.70\n"
         "Central do Brasil; 8.00\n"
         "Tropa de Elite; 8.00\n"
         "Ainda Estou Aqui; 8.20\n"
         "Cidade de Deus; 8.60\n"
         "O Auto da Compadecida; 8.60")]
   ["QUERY onde (genero = \"acao\" ou genero = \"suspense\") e nao ano < 2010 | selecionar titulo"
    "Bacurau"]
   ["QUERY onde genero = \"acao\" ou genero = \"suspense\" e ano < 2010 | selecionar titulo"
    "Tropa de Elite"]
   ["QUERY onde nota = 8 | selecionar titulo"
    (str "Central do Brasil\nTropa de Elite")]
   ["QUERY onde nota != 8.6 | contar" "6"]
   ["QUERY onde nao nota >= 8 | selecionar titulo"
    (str "Bacurau\nQue Horas Ela Volta\nAquarius")]
   ["QUERY soma duracao" "987"]
   ["QUERY soma nota" "64.00"]
   ["QUERY media nota" "8.00"]
   ["QUERY agrupar por genero com media duracao"
    (str "acao; 115.00\ncomedia; 104.00\ndrama; 127.40\nsuspense; 131.00")]
   ["QUERY agrupar por genero com soma duracao"
    (str "acao; 115\ncomedia; 104\ndrama; 637\nsuspense; 131")]
   ["QUERY agrupar por nota com contar"
    (str "7.40; 1\n7.50; 1\n7.70; 1\n8.00; 2\n8.20; 1\n8.60; 2")]
   ["QUERY onde ano >= 2010 | agrupar por genero com contar"
    (str "drama; 3\nsuspense; 1")]
   ["QUERY onde ano > 3000 | contar" "0"]
   ["QUERY onde ano > 3000 | soma duracao" "0"]
   ["QUERY onde ano > 3000 | media nota" "0.00"]
   ["QUERY onde ano > 3000" "(vazio)"]
   ["QUERY onde ano > 3000 | agrupar por genero com contar" "(vazio)"]
   ["QUERY onde diretor = \"x\" ou estudio = \"y\"" :erro]
   ["QUERY selecionar titulo, pais, idioma" :erro]
   ["QUERY onde ano = \"x\" e pais = \"BR\" | soma titulo" :erro]
   ["QUERY ordenar por diretor" :erro]
   ["QUERY soma titulo" :erro]
   ["QUERY |" :erro]
   ["QUERY voar" :erro]
   ["QUERY onde titulo contem \"de\"" :erro]
   ["QUERY pular 2" :erro]
   ["QUERY limitar abc" :erro]
   ["QUERY contar | limitar 2" :erro]
   ["QUERY selecionar titulo | onde ano > 2000" :erro]
   ["QUERY selecionar titulo | contar" :erro]
   ["QUERY minimo ano" :erro]
   ["QUERY onde (ano > 2000" :erro]
   ["QUERY ordenar ano" :erro]
   ["QUERY agrupar por genero" :erro]
   ["QUERY onde ano >" :erro]
   ["" :erro]
   ["query contar" :erro]
   ["COMANDO_INEXISTENTE" :erro]
   ["QUERY contar" "8"]
   ["EXIT" ""]])

(def ^:dynamic *csv-path* nil)

(defn- temporary-csv [content]
  (let [file (java.io.File/createTempFile "consultas-main-" ".csv")]
    (spit file content)
    file))

(use-fixtures :once
  (fn [run-tests]
    (let [file (temporary-csv films-csv)]
      (try
        (binding [*csv-path* (.getAbsolutePath file)]
          (run-tests))
        (finally
          (.delete file))))))

(defn- run-session [input]
  (with-out-str
    (with-in-str input
      (cli/-main *csv-path*))))

(defn- session-blocks [output]
  (mapv str/trim-newline (rest (str/split output #"> " -1))))

(defn- run-subprocess [args input]
  (let [process (.start
                 (doto (ProcessBuilder. args)
                   (.directory (java.io.File. "."))
                   (.redirectErrorStream true)))
        read-output (future (slurp (.getInputStream process)))]
    (with-open [output (.getOutputStream process)]
      (.write output (.getBytes input java.nio.charset.StandardCharsets/UTF_8)))
    {:output @read-output :exit-code (.waitFor process)}))

(deftest session-executes-query-and-survives-errors
  (let [output (run-session (str "QUERY onde diretor = \"x\"\n"
                                 "QUERY media nota\n"
                                 "EXIT\n"))]
    (is (str/starts-with? output "> "))
    (is (re-find #"ERRO:.*diretor" output))
    (is (re-find #"8\.00" output))
    (is (str/ends-with? output "> "))))

(deftest session-ends-at-end-of-input
  (let [output (run-session "QUERY contar\n")]
    (is (= 2 (count (re-seq #"> " output))))
    (is (str/ends-with? output "8\n> "))))

(deftest query-battery-is-covered-in-process
  (let [input (str (str/join "\n" (map first battery-cases)) "\n")
        output (run-session input)
        blocks (session-blocks output)]
    (is (= (count battery-cases) (count blocks)))
    (doseq [[[command expected] block] (map vector battery-cases blocks)]
      (testing (pr-str command)
        (is (if (= :erro expected)
              (str/starts-with? block "ERRO:")
              (= expected block)))))
    (is (re-find #"ERRO:.*diretor" output))
    (is (re-find #"ERRO:.*pais" output))
    (is (re-find #"ERRO:.*ano" output))
    (is (re-find #"ERRO: linha em branco" output))
    (is (re-find #"ERRO: comando desconhecido" output))))

(deftest invalid-initialization-fails-without-opening-the-session
  (let [missing (str "/tmp/consultas-inexistente-"
                     (java.util.UUID/randomUUID) ".csv")
        {:keys [output exit-code]} (run-subprocess ["clojure" "-M:run" missing] "")]
    (is (= 1 exit-code))
    (is (str/starts-with? output "ERRO:"))
    (is (= 1 (count (str/split-lines output))))
    (is (not (re-find #"> " output)))
    (is (not (re-find #"(?i)exception|\tat " output))))
  (let [malformed (temporary-csv "nome:texto\na\n\nb")]
    (try
      (let [{:keys [output exit-code]}
            (run-subprocess ["clojure" "-M:run" (.getAbsolutePath malformed)] "")]
        (is (= 1 exit-code))
        (is (str/starts-with? output "ERRO:"))
        (is (= 1 (count (str/split-lines output))))
        (is (not (re-find #"> " output)))
        (is (not (re-find #"(?i)exception|\tat " output))))
      (finally
        (.delete malformed))))
  (let [{:keys [output exit-code]} (run-subprocess ["clojure" "-M:run" *csv-path*]
                                                   "EXIT\n")]
    (is (zero? exit-code))
    (is (str/starts-with? output "> "))
    (is (= 1 (count (re-seq #"> " output))))))
