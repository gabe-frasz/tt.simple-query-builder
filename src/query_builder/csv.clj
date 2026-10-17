(ns query-builder.csv
  (:require [clojure.string :as str]))

(def ^:private identifier-pattern #"[\p{L}\p{N}_-]+")
(def ^:private csv-type-text
  {"integer" :integer "decimal" :decimal "text" :text})
(def ^:private integer-pattern #"[+-]?\d+")
(def ^:private decimal-pattern #"[+-]?(?:\d+\.\d*|\.\d+)(?:[eE][+-]?\d+)?")

(defn- invalid-csv [line message]
  (throw (ex-info (str "invalid CSV at line " line ": " message)
                  {:line line})))

(defn- csv-parts [line]
  (vec (.split ^String line ";" -1)))

(defn- parse-declaration [declaration field-number line-number]
  (let [parts (str/split declaration #":" -1)]
    (when-not (= 2 (count parts))
      (invalid-csv line-number
                   (str "malformed header at field " field-number)))
    (let [name (str/trim (first parts))
          type-text (str/trim (second parts))
          type (get csv-type-text type-text)]
      (when-not (and (seq name) (re-matches identifier-pattern name))
        (invalid-csv line-number
                     (str "invalid field name at field " field-number)))
      (when-not type
        (invalid-csv line-number
                     (str "unknown type at field " name ": " type-text)))
      [(keyword name) type])))

(defn- parse-header [line]
  (when (str/blank? line)
    (invalid-csv 1 "empty header"))
  (let [declarations (csv-parts line)
        schema (mapv (fn [index declaration]
                       (parse-declaration declaration (inc index) 1))
                     (range)
                     declarations)
        names (map first schema)]
    (when (not= (count names) (count (distinct names)))
      (invalid-csv 1 "duplicate field names"))
    schema))

(defn- parse-value [value type field line-number]
  (when (empty? value)
    (invalid-csv line-number (str "missing value at field " field)))
  (cond
    (= type :text) value

    (= type :integer) (let [text (str/trim value)]
                        (when-not (re-matches integer-pattern text)
                          (invalid-csv line-number
                                       (str "invalid integer at field " field)))
                        (try
                          (Long/parseLong text)
                          (catch NumberFormatException _
                            (try
                              (bigint (java.math.BigInteger. text))
                              (catch NumberFormatException _
                                (invalid-csv line-number
                                             (str "invalid integer at field " field)))))))

    (= type :decimal) (let [text (str/trim value)]
                        (when-not (re-matches decimal-pattern text)
                          (invalid-csv line-number
                                       (str "invalid decimal at field " field)))
                        (try
                          (java.math.BigDecimal. text)
                          (catch NumberFormatException _
                            (invalid-csv line-number
                                         (str "invalid decimal at field " field)))))

    :else (invalid-csv line-number
                       (str "unknown type at field " field))))

(defn- parse-record [schema line line-number]
  (when (empty? line)
    (invalid-csv line-number "empty line between records"))
  (let [values (csv-parts line)]
    (when-not (= (count schema) (count values))
      (invalid-csv line-number
                   (str "wrong number of fields: expected "
                        (count schema) ", received " (count values))))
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

(defn csv->data
  "Converts the textual content of a semicolon-delimited CSV into an ordered
   schema and record maps, without performing I/O."
  [content]
  (let [lines (split-lines (or content ""))]
    (when (empty? lines)
      (invalid-csv 1 "empty file"))
    (let [schema (parse-header (first lines))
          records (mapv (fn [index line]
                          (parse-record schema line (+ index 2)))
                        (range)
                        (rest lines))]
      {:schema schema :records records})))
