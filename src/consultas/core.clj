(ns consultas.core
  (:require [clojure.string :as str]
            [consultas.compilador :as compilador]
            [consultas.sintaxe :as sintaxe]))

(def ^:private identifier-pattern #"[\p{L}\p{N}_-]+")
(def ^:private csv-type-text
  {"inteiro" :inteiro "decimal" :decimal "texto" :texto})
(def ^:private integer-pattern #"[+-]?\d+")
(def ^:private decimal-pattern #"[+-]?(?:\d+\.\d*|\.\d+)(?:[eE][+-]?\d+)?")

(defn- invalid-csv [line message]
  (throw (ex-info (str "CSV invalido na linha " line ": " message)
                  {:line line})))

(defn- csv-parts [line]
  (vec (.split ^String line ";" -1)))

(defn- parse-declaration [declaration field-number line-number]
  (let [parts (str/split declaration #":" -1)]
    (when-not (= 2 (count parts))
      (invalid-csv line-number
                   (str "cabecalho malformado no campo " field-number)))
    (let [name (str/trim (first parts))
          type-text (str/trim (second parts))
          type (get csv-type-text type-text)]
      (when-not (and (seq name) (re-matches identifier-pattern name))
        (invalid-csv line-number
                     (str "nome de campo invalido no campo " field-number)))
      (when-not type
        (invalid-csv line-number
                     (str "tipo desconhecido no campo " name ": " type-text)))
      [(keyword name) type])))

(defn- parse-header [line]
  (when (str/blank? line)
    (invalid-csv 1 "cabecalho vazio"))
  (let [declarations (csv-parts line)
        schema (mapv (fn [index declaration]
                       (parse-declaration declaration (inc index) 1))
                     (range)
                     declarations)
        names (map first schema)]
    (when (not= (count names) (count (distinct names)))
      (invalid-csv 1 "nomes de campo duplicados"))
    schema))

(defn- parse-value [value type field line-number]
  (when (empty? value)
    (invalid-csv line-number (str "valor ausente no campo " field)))
  (cond
    (= type :texto) value

    (= type :inteiro) (let [text (str/trim value)]
                        (when-not (re-matches integer-pattern text)
                          (invalid-csv line-number
                                       (str "inteiro invalido no campo " field)))
                        (try
                          (Long/parseLong text)
                          (catch NumberFormatException _
                            (try
                              (bigint (java.math.BigInteger. text))
                              (catch NumberFormatException _
                                (invalid-csv line-number
                                             (str "inteiro invalido no campo " field)))))))

    (= type :decimal) (let [text (str/trim value)]
                        (when-not (re-matches decimal-pattern text)
                          (invalid-csv line-number
                                       (str "decimal invalido no campo " field)))
                        (try
                          (java.math.BigDecimal. text)
                          (catch NumberFormatException _
                            (invalid-csv line-number
                                         (str "decimal invalido no campo " field)))))

    :else (invalid-csv line-number
                       (str "tipo desconhecido no campo " field))))

(defn- parse-record [schema line line-number]
  (when (empty? line)
    (invalid-csv line-number "linha vazia entre registros"))
  (let [values (csv-parts line)]
    (when-not (= (count schema) (count values))
      (invalid-csv line-number
                   (str "quantidade de campos incorreta: esperado "
                        (count schema) ", recebido " (count values))))
    (reduce (fn [record [[field type] value]]
              (assoc record field (parse-value value type field line-number)))
            {}
            (map vector schema values))))

(defn- split-lines [text]
  (let [lines (str/split text #"\r\n|\n|\r" -1)]
    (if (and (> (count lines) 1)
             (re-find #"(?:\r\n|\n|\r)$" text))
      (pop lines)
      lines)))

(defn csv->dados
  "Converts the textual content of a semicolon-delimited CSV into an ordered
   schema and record maps, without performing I/O."
  [content]
  (let [lines (split-lines (or content ""))]
    (when (empty? lines)
      (invalid-csv 1 "arquivo vazio"))
    (let [schema (parse-header (first lines))
          records (mapv (fn [index line]
                          (parse-record schema line (+ index 2)))
                        (range)
                        (rest lines))]
      {:esquema schema :registros records})))

(defn consulta
  "Creates an empty query, which represents all records in original order."
  []
  {:estagios [] :terminal nil})

(defn analisar
  "Parses query text without the QUERY command into a pure data AST."
  [text]
  (sintaxe/analisar text))

(defn- finished? [query]
  (or (some? (:terminal query))
      (some #(= :selecionar (first %)) (:estagios query))))

(defn- append-stage [query stage]
  (if (finished? query)
    (update query :erros (fnil conj [])
            "nao e permitido acrescentar um elemento apos o final da consulta")
    (update query :estagios conj stage)))

(defn onde
  "Derives a query by appending a filter expression."
  [query expression]
  (append-stage query [:onde expression]))

(defn selecionar
  "Derives a query by appending its final field projection."
  [query fields]
  (append-stage query [:selecionar fields]))

(defn ordenar-por
  "Derives a query by appending an ascending or descending ordering."
  [query field order]
  (append-stage query [:ordenar-por field order]))

(defn limitar
  "Derives a query with a non-negative integer limit."
  [query amount]
  (append-stage query [:limitar amount]))

(defn executar
  "Validates and executes the query against data with schema and records."
  [query data]
  (let [{:keys [erros pipeline terminal-fn has-terminal?]}
        (compilador/compilar-consulta query data)]
    (if (seq erros)
      {:erros erros}
      (let [result (pipeline (:registros data))]
        (if has-terminal?
          (terminal-fn result)
          result)))))
