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

(def ^:private usage
  (str "Usage: clojure -M:run <file.csv>\n"
       "\n"
       "Runs an interactive query session over a semicolon-delimited CSV file.\n"
       "Inside the session, \\help lists the meta-commands and the query syntax."))

(def ^:private session-help
  (str "Meta-commands:\n"
       "  \\help    show this help\n"
       "  \\schema  show each field as field: type, in header order\n"
       "  \\quit    exit the session\n"
       "\n"
       "Query syntax:\n"
       "  stages:      where <expr> | order by <field> [desc] | limit <n> | select <field>[, ...]\n"
       "  terminals:   count | sum <field> | avg <field> | group by <field> with <aggregation>\n"
       "  expressions: = != < <= > >=, and, or, not, parentheses\n"
       "\n"
       "Examples:\n"
       "  where genre = \"drama\" and rating >= 8 | order by rating desc | limit 3\n"
       "  group by genre with avg rating\n"
       "\n"
       "See the README for the full language reference."))

(defn- print-error [message]
  (binding [*out* *err*]
    (println (str "ERROR: " message))))

(defn- print-session-error [message]
  (println (str "ERROR: " message)))

(defn- print-schema [schema]
  (doseq [[field type] schema]
    (println (str (name field) ": " (name type)))))

(defn- run-query [line data]
  (let [query (core/parse line)
        result (core/execute query data)]
    (if (and (map? result) (contains? result :errors))
      (throw (ex-info (error-message result) {:type :validation}))
      (print-result result query data))))

(defn- run-meta-command [command data]
  (case command
    "\\quit" :quit
    "\\help" (println session-help)
    "\\schema" (print-schema (:schema data))
    (throw (ex-info (str "unknown meta-command: " command)
                    {:type :meta-command}))))

(defn- execute-line [line data]
  (let [command (str/triml line)]
    (cond
      (str/blank? line) :continue
      (str/starts-with? command "\\") (run-meta-command (str/trim command) data)
      :else (run-query line data))))

(defn- session! [data]
  (loop []
    (print "> ")
    (flush)
    (when-let [line (read-line)]
      (let [result (try
                     (execute-line line data)
                     (catch Exception error
                       (print-session-error (.getMessage error))
                       :continue))]
        (when-not (= :quit result)
          (recur))))))

(defn- read-csv [path]
  (try
    (csv/csv->data (slurp path))
    (catch Exception error
      {:errors [(.getMessage error)]})))

(defn run
  "Runs the CLI over the arguments, returning the process exit code."
  [args]
  (cond
    (some #{"-h" "--help"} args)
    (do (println usage) 0)

    (not= 1 (count args))
    (do (print-error (if (empty? args)
                       "provide the path to a CSV file"
                       "provide only one CSV path"))
        1)

    :else
    (let [data (read-csv (first args))]
      (if (contains? data :errors)
        (do (print-error (first (:errors data))) 1)
        (do (session! data) 0)))))

(defn -main [& args]
  (System/exit (run args)))
