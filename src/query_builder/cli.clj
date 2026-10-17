(ns query-builder.cli
  (:require [clojure.string :as str]
            [query-builder.core :as core]
            [query-builder.csv :as csv]))

(defn- aggregation-type [aggregation types]
  (let [[type field] aggregation]
    (case type
      :contar :inteiro
      :soma (get types field)
      :media :decimal)))

(defn- format-decimal [value]
  (.toPlainString
   (.setScale (bigdec value) 2 java.math.RoundingMode/HALF_UP)))

(defn- format-value [value type]
  (if (= :decimal type)
    (format-decimal value)
    (str value)))

(defn- format-record [record fields types]
  (str/join "; "
            (map (fn [field]
                   (format-value (get record field) (get types field)))
                 fields)))

(defn- output-fields [query schema]
  (or (some (fn [[type fields]]
              (when (= :selecionar type) fields))
            (:estagios query))
      (mapv first schema)))

(defn- print-records [records query schema types]
  (let [records (seq records)]
    (if-not records
      (println "(vazio)")
      (let [fields (output-fields query schema)]
        (doseq [record records]
          (println (format-record record fields types)))))))

(defn- print-groups [groups field aggregation types]
  (if (empty? groups)
    (println "(vazio)")
    (let [key-type (get types field)
          value-type (aggregation-type aggregation types)]
      (doseq [[key value] groups]
        (println (str (format-value key key-type)
                      "; "
                      (format-value value value-type)))))))

(defn- print-result [result query data]
  (let [terminal (:terminal query)
        schema (:esquema data)
        types (into {} schema)]
    (if-not terminal
      (print-records result query schema types)
      (let [[type] terminal]
        (case type
          :agrupar-por
          (let [[_ field aggregation] terminal]
            (print-groups result field aggregation types))

          :contar
          (println (format-value result :inteiro))

          :soma
          (let [[_ field] terminal]
            (println (format-value result (get types field))))

          :media
          (println (format-value result :decimal)))))))

(defn- error-message [result]
  (str/replace (str/join "; " (:erros result))
               #":([\p{L}\p{N}_-]+)" "$1"))

(defn- execute-command [line data]
  (cond
    (str/blank? line)
    (throw (ex-info "linha em branco" {:type :command}))

    (= "EXIT" line)
    :exit

    :else
    (if-let [[_ text] (re-matches #"(?s)[ \t]*QUERY(?:[ \t]+(.*))?[ \t]*" line)]
      (let [query (core/analisar (or text ""))
            result (core/executar query data)]
        (if (and (map? result) (contains? result :erros))
          (throw (ex-info (error-message result) {:type :validation}))
          (print-result result query data)))
      (throw (ex-info "comando desconhecido" {:type :command})))))

(defn- session! [data]
  (loop []
    (print "> ")
    (flush)
    (when-let [line (read-line)]
      (let [result (try
                     (execute-command line data)
                     (catch Exception error
                       (println (str "ERRO: " (.getMessage error)))
                       :continue))]
        (when-not (= :exit result)
          (recur))))))

(defn- read-csv [path]
  (try
    (csv/csv->dados (slurp path))
    (catch Exception error
      {:erros [(.getMessage error)]})))

(defn- fail-initialization! [message]
  (binding [*out* *err*]
    (println (str "ERRO: " message)))
  (System/exit 1))

(defn- initialize-session! [args]
  (when-not (= 1 (count args))
    (fail-initialization!
     (if (empty? args)
       "informe o caminho do CSV"
       "informe somente um caminho de CSV")))
  (let [data (read-csv (first args))]
    (if (contains? data :erros)
      (fail-initialization! (first (:erros data)))
      (session! data))))

(defn -main [& args]
  (initialize-session! args))
