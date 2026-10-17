(ns query-builder.csv-test
  (:require [clojure.test :refer [deftest is]]
            [query-builder.csv :as csv]))

(deftest csv-derives-schema-and-preserves-text
  (is (= {:esquema [[:nome :texto] [:ano :inteiro] [:nota :decimal]]
          :registros [{:nome "  Filme  " :ano 2024 :nota 8.60M}]}
         (csv/csv->dados
          (str "nome:texto;ano:inteiro;nota:decimal\r\n"
               "  Filme  ; 2024 ; 8.6\r\n"))))
  (is (= 123.0M (get-in (csv/csv->dados
                         "chave:inteiro;valor:decimal\n123;1.23e2")
                        [:registros 0 :valor])))
  (is (= 0.1234567890123456789M
         (get-in (csv/csv->dados
                  "valor:decimal\n0.1234567890123456789")
                 [:registros 0 :valor]))))

(deftest csv-accepts-header-only-and-missing-final-newline
  (is (= [] (:registros (csv/csv->dados "nome:texto;ano:inteiro\r\n"))))
  (is (= [{:nome "um" :ano 1}]
         (:registros (csv/csv->dados "nome:texto;ano:inteiro\num;1")))))

(deftest csv-rejects-malformed-files
  (is (every?
       (fn [text]
         (try
           (csv/csv->dados text)
           false
           (catch clojure.lang.ExceptionInfo _ true)))
       ["nome:texto;nome:inteiro\na;1"
        "nome:texto;ano:inteiro\na;nao-numero"
        "nome:texto\na\n\nb"
        "nome:texto;\na;1"
        "nome:texto;ano:inteiro\na;1;extra"
        "nome:texto;ano:decimal\na;NaN"
        "nome:texto;ano:desconhecido\na;1"])))
