(ns query-builder.csv-test
  (:require [clojure.test :refer [deftest is]]
            [query-builder.csv :as csv]))

(deftest derives-schema-and-preserves-text
  (is (= {:schema [[:name :text] [:year :integer] [:rating :decimal]]
          :records [{:name "  Film  " :year 2024 :rating 8.60M}]}
         (csv/csv->data
          (str "name:text;year:integer;rating:decimal\r\n"
               "  Film  ; 2024 ; 8.6\r\n"))))
  (is (= 123.0M (get-in (csv/csv->data
                         "key:integer;value:decimal\n123;1.23e2")
                        [:records 0 :value])))
  (is (= 0.1234567890123456789M
         (get-in (csv/csv->data
                  "value:decimal\n0.1234567890123456789")
                 [:records 0 :value]))))

(deftest accepts-header-only-and-missing-final-newline
  (is (= [] (:records (csv/csv->data "name:text;year:integer\r\n"))))
  (is (= [{:name "one" :year 1}]
         (:records (csv/csv->data "name:text;year:integer\none;1")))))

(deftest rejects-malformed-files
  (is (every?
       (fn [text]
         (try
           (csv/csv->data text)
           false
           (catch clojure.lang.ExceptionInfo _ true)))
       ["name:text;name:integer\none;1"
        "name:text;year:integer\none;not-a-number"
        "name:text\none\n\ntwo"
        "name:text;\none;1"
        "name:text;year:integer\none;1;extra"
        "name:text;year:decimal\none;NaN"
        "name:text;year:unknown\none;1"])))
