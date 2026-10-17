(ns query-builder.cli
  (:require [clojure.string :as str]
            [query-builder.core :as core]
            [query-builder.csv :as csv]))

(defn- aggregation-type [aggregation types]
  (let [[type field] aggregation]
    (case type
      :count :integer
      :sum (get types field)
      :avg :decimal)))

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
              (when (= :select type) fields))
            (:stages query))
      (mapv first schema)))

(defn- print-records [records query schema types]
  (let [records (seq records)]
    (if-not records
      (println "(empty)")
      (let [fields (output-fields query schema)]
        (doseq [record records]
          (println (format-record record fields types)))))))

(defn- print-groups [groups field aggregation types]
  (if (empty? groups)
    (println "(empty)")
    (let [key-type (get types field)
          value-type (aggregation-type aggregation types)]
      (doseq [[key value] groups]
        (println (str (format-value key key-type)
                      "; "
                      (format-value value value-type)))))))

(defn- print-result [result query data]
  (let [terminal (:terminal query)
        schema (:schema data)
        types (into {} schema)]
    (if-not terminal
      (print-records result query schema types)
      (let [[type] terminal]
        (case type
          :group-by
          (let [[_ field aggregation] terminal]
            (print-groups result field aggregation types))

          :count
          (println (format-value result :integer))

          :sum
          (let [[_ field] terminal]
            (println (format-value result (get types field))))

          :avg
          (println (format-value result :decimal)))))))

(defn- error-message [result]
  (str/replace (str/join "; " (:errors result))
               #":([\p{L}\p{N}_-]+)" "$1"))

(defn- execute-command [line data]
  (cond
    (str/blank? line)
    (throw (ex-info "blank line" {:type :command}))

    (= "EXIT" line)
    :exit

    :else
    (if-let [[_ text] (re-matches #"(?s)[ \t]*QUERY(?:[ \t]+(.*))?[ \t]*" line)]
      (let [query (core/parse (or text ""))
            result (core/execute query data)]
        (if (and (map? result) (contains? result :errors))
          (throw (ex-info (error-message result) {:type :validation}))
          (print-result result query data)))
      (throw (ex-info "unknown command" {:type :command})))))

(defn- session! [data]
  (loop []
    (print "> ")
    (flush)
    (when-let [line (read-line)]
      (let [result (try
                     (execute-command line data)
                     (catch Exception error
                       (println (str "ERROR: " (.getMessage error)))
                       :continue))]
        (when-not (= :exit result)
          (recur))))))

(defn- read-csv [path]
  (try
    (csv/csv->data (slurp path))
    (catch Exception error
      {:errors [(.getMessage error)]})))

(defn- fail-initialization! [message]
  (binding [*out* *err*]
    (println (str "ERROR: " message)))
  (System/exit 1))

(defn- initialize-session! [args]
  (when-not (= 1 (count args))
    (fail-initialization!
     (if (empty? args)
       "provide the path to a CSV file"
       "provide only one CSV path")))
  (let [data (read-csv (first args))]
    (if (contains? data :errors)
      (fail-initialization! (first (:errors data)))
      (session! data))))

(defn -main [& args]
  (initialize-session! args))
