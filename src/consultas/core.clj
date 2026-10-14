(ns consultas.core
  (:require [clojure.string :as str]
            [consultas.compilador :as compilador]
            [consultas.sintaxe :as sintaxe]))

(def ^:private identificador-pattern #"[\p{L}\p{N}_-]+")
(def ^:private tipo-texto-csv
  {"inteiro" :inteiro "decimal" :decimal "texto" :texto})
(def ^:private inteiro-pattern #"[+-]?\d+")
(def ^:private decimal-pattern #"[+-]?(?:\d+\.\d*|\.\d+)(?:[eE][+-]?\d+)?")

(defn- csv-invalido [linha mensagem]
  (throw (ex-info (str "CSV invalido na linha " linha ": " mensagem)
                  {:linha linha})))

(defn- partes-csv [linha]
  (vec (.split ^String linha ";" -1)))

(defn- analisar-declaracao [declaracao numero-campo numero-linha]
  (let [partes (str/split declaracao #":" -1)]
    (when-not (= 2 (count partes))
      (csv-invalido numero-linha
                    (str "cabecalho malformado no campo " numero-campo)))
    (let [nome (str/trim (first partes))
          tipo-texto (str/trim (second partes))
          tipo (get tipo-texto-csv tipo-texto)]
      (when-not (and (seq nome) (re-matches identificador-pattern nome))
        (csv-invalido numero-linha
                      (str "nome de campo invalido no campo " numero-campo)))
      (when-not tipo
        (csv-invalido numero-linha
                      (str "tipo desconhecido no campo " nome ": " tipo-texto)))
      [(keyword nome) tipo])))

(defn- parsear-cabecalho [linha]
  (when (str/blank? linha)
    (csv-invalido 1 "cabecalho vazio"))
  (let [declaracoes (partes-csv linha)
        esquema (mapv (fn [indice declaracao]
                        (analisar-declaracao declaracao (inc indice) 1))
                      (range)
                      declaracoes)
        nomes (map first esquema)]
    (when (not= (count nomes) (count (distinct nomes)))
      (csv-invalido 1 "nomes de campo duplicados"))
    esquema))

(defn- parsear-valor [valor tipo campo numero-linha]
  (when (empty? valor)
    (csv-invalido numero-linha (str "valor ausente no campo " campo)))
  (cond
    (= tipo :texto) valor

    (= tipo :inteiro) (let [texto (str/trim valor)]
               (when-not (re-matches inteiro-pattern texto)
                 (csv-invalido numero-linha
                               (str "inteiro invalido no campo " campo)))
               (try
                 (Long/parseLong texto)
                 (catch NumberFormatException _
                   (try
                     (bigint (java.math.BigInteger. texto))
                     (catch NumberFormatException _
                       (csv-invalido numero-linha
                                     (str "inteiro invalido no campo " campo)))))))

    (= tipo :decimal) (let [texto (str/trim valor)]
               (when-not (re-matches decimal-pattern texto)
                 (csv-invalido numero-linha
                               (str "decimal invalido no campo " campo)))
               (try
                 (java.math.BigDecimal. texto)
                  (catch NumberFormatException _
                    (csv-invalido numero-linha
                                  (str "decimal invalido no campo " campo)))))

    :else (csv-invalido numero-linha
                        (str "tipo desconhecido no campo " campo))))

(defn- parsear-registro [esquema linha numero-linha]
  (when (empty? linha)
    (csv-invalido numero-linha "linha vazia entre registros"))
  (let [valores (partes-csv linha)]
    (when-not (= (count esquema) (count valores))
      (csv-invalido numero-linha
                    (str "quantidade de campos incorreta: esperado "
                         (count esquema) ", recebido " (count valores))))
    (reduce (fn [registro [[campo tipo] valor]]
              (assoc registro campo (parsear-valor valor tipo campo numero-linha)))
            {}
            (map vector esquema valores))))

(defn- separar-linhas [texto]
  (let [linhas (str/split texto #"\r\n|\n|\r" -1)]
    (if (and (> (count linhas) 1)
             (re-find #"(?:\r\n|\n|\r)$" texto))
      (pop linhas)
      linhas)))

(defn csv->dados
  "Converte o conteudo textual de um CSV delimitado por ponto e virgula em
   esquema ordenado e mapas de registros, sem realizar I/O."
  [conteudo]
  (let [linhas (separar-linhas (or conteudo ""))]
    (when (empty? linhas)
      (csv-invalido 1 "arquivo vazio"))
      (let [esquema (parsear-cabecalho (first linhas))
            registros (mapv (fn [indice linha]
                           (parsear-registro esquema linha (+ indice 2)))
                         (range)
                         (rest linhas))]
      {:esquema esquema :registros registros})))

(defn consulta
  "Cria uma consulta vazia, que representa todos os registros na ordem original."
  []
  {:estagios [] :terminal nil})

(defn analisar
  "Analisa texto de consulta sem o comando QUERY em uma AST de dados puros."
  [texto]
  (sintaxe/analisar texto))

(defn- finalizada? [consulta]
  (or (some? (:terminal consulta))
      (some #(= :selecionar (first %)) (:estagios consulta))))

(defn- acrescentar-estagio [consulta estagio]
  (if (finalizada? consulta)
    (update consulta :erros (fnil conj [])
            "nao e permitido acrescentar um elemento apos o final da consulta")
    (update consulta :estagios conj estagio)))

(defn onde
  "Deriva uma consulta acrescentando uma expressao de filtro."
  [consulta expressao]
  (acrescentar-estagio consulta [:onde expressao]))

(defn selecionar
  "Deriva uma consulta acrescentando sua projecao final de campos."
  [consulta campos]
  (acrescentar-estagio consulta [:selecionar campos]))

(defn ordenar-por
  "Deriva uma consulta acrescentando uma ordenacao crescente ou decrescente."
  [consulta campo ordem]
  (acrescentar-estagio consulta [:ordenar-por campo ordem]))

(defn limitar
  "Deriva uma consulta com limite inteiro nao negativo."
  [consulta quantidade]
  (acrescentar-estagio consulta [:limitar quantidade]))

(defn executar
  "Valida e executa a consulta sobre dados com esquema e registros."
  [consulta dados]
  (let [{:keys [erros pipeline terminal-fn tem-terminal?]}
        (compilador/compilar-consulta consulta dados)]
    (if (seq erros)
      {:erros erros}
      (let [resultado (pipeline (:registros dados))]
        (if tem-terminal?
          (terminal-fn resultado)
          resultado)))))
