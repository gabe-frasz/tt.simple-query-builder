(ns query-builder.core
  (:require [query-builder.compiler :as compiler]
            [query-builder.parser :as parser]))

(defn query
  "Creates an empty query, which represents all records in original order."
  []
  {:stages [] :terminal nil})

(defn parse
  "Parses query text into a pure data AST."
  [text]
  (parser/parse text))

(defn- append-stage
  "Derives a query with an appended stage. A pending terminal moves into the
   stages, so continuing a finalized query yields data that execution refuses."
  [query stage]
  (let [query (if (some? (:terminal query))
                (-> query
                    (update :stages conj (:terminal query))
                    (assoc :terminal nil))
                query)]
    (update query :stages conj stage)))

(defn where
  "Derives a query by appending a filter expression."
  [query expression]
  (append-stage query [:where expression]))

(defn select
  "Derives a query by appending its final field projection."
  [query fields]
  (append-stage query [:select fields]))

(defn order-by
  "Derives a query by appending an ascending or descending ordering."
  [query field order]
  (append-stage query [:order-by field order]))

(defn limit
  "Derives a query with a non-negative integer limit."
  [query amount]
  (append-stage query [:limit amount]))

(defn execute
  "Validates and executes the query against data with schema and records."
  [query data]
  (let [{:keys [errors pipeline terminal-fn has-terminal?]}
        (compiler/compile-query query data)]
    (if (seq errors)
      {:errors errors}
      (let [result (pipeline (:records data))]
        (if has-terminal?
          (terminal-fn result)
          result)))))
