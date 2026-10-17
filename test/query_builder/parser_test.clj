(ns query-builder.parser-test
  (:require [clojure.test :refer [deftest is]]
            [query-builder.core :as core]))

(deftest produces-an-ast-per-element
  (is (= {:stages [] :terminal nil} (core/parse "")))
  (is (= {:stages [[:where [:= :genre "drama"]]] :terminal nil}
         (core/parse "where genre = \"drama\"")))
  (is (= {:stages [[:order-by :rating :asc]] :terminal nil}
         (core/parse "order by rating")))
  (is (= {:stages [[:order-by :rating :desc]] :terminal nil}
         (core/parse "order by rating desc")))
  (is (= {:stages [[:limit 3]] :terminal nil}
         (core/parse "limit 3")))
  (is (= {:stages [[:select [:title :year]]] :terminal nil}
         (core/parse "select title, year")))
  (is (= {:stages [] :terminal [:count]}
         (core/parse "count")))
  (is (= {:stages [] :terminal [:sum :rating]}
         (core/parse "sum rating")))
  (is (= {:stages [] :terminal [:avg :rating]}
         (core/parse "avg rating")))
  (is (= {:stages [] :terminal [:group-by :genre [:count]]}
         (core/parse "group by genre with count")))
  (is (= {:stages [] :terminal [:group-by :genre [:avg :rating]]}
         (core/parse "group by genre with avg rating"))))

(deftest applies-precedence-parentheses-and-not
  (is (= {:stages [[:where [:or [:and [:= :genre "drama"] [:>= :rating 8]]
                              [:< :year 2000]]]]
          :terminal nil}
         (core/parse "where genre = \"drama\" and rating >= 8 or year < 2000")))
  (is (= {:stages [[:where [:not [:< :year 2010]]]] :terminal nil}
         (core/parse "where not year < 2010")))
  (is (= {:stages [[:where [:and [:or [:= :genre "action"] [:= :genre "thriller"]]
                              [:not [:< :year 2010]]]]]
          :terminal nil}
         (core/parse "where (genre = \"action\" or genre = \"thriller\") and not year < 2010"))))

(deftest keeps-pipeline-order
  (is (= {:stages [[:where [:= :genre "drama"]]
                   [:order-by :rating :desc]
                   [:limit 1]
                   [:select [:title :rating]]]
          :terminal nil}
         (core/parse "where genre = \"drama\" | order by rating desc | limit 1 | select title, rating"))))

(deftest tolerates-whitespace-and-tabs
  (is (= {:stages [[:where [:= :code " x,| (y) "]]
                   [:select [:code]]]
          :terminal nil}
         (core/parse "  \t where code = \" x,| (y) \" |\tselect code \t"))))

(deftest rejects-malformed-query
  (is (every?
       (fn [text]
         (try
           (core/parse text)
           false
           (catch clojure.lang.ExceptionInfo _ true)))
       ["where year >" "where (year > 2000" "order year"
        "group by genre" "count | limit 2" "count | limit 1"
        "select title | count" "where text = \"unterminated"
        "where title = \"text \"inner\"\""
        "where (year > 1))"
        "where year > 1 desc"])))
