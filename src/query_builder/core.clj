(ns query-builder.core
  (:require [query-builder.compiler :as compiler]
            [query-builder.parser :as parser]))

(defn consulta
  "Creates an empty query, which represents all records in original order."
  []
  {:estagios [] :terminal nil})

(defn analisar
  "Parses query text without the QUERY command into a pure data AST."
  [text]
  (parser/analisar text))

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
        (compiler/compilar-consulta query data)]
    (if (seq erros)
      {:erros erros}
      (let [result (pipeline (:registros data))]
        (if has-terminal?
          (terminal-fn result)
          result)))))
