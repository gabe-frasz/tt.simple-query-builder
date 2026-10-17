(ns query-builder.core-test
  (:require [clojure.test :refer [deftest is]]
            [query-builder.core :as core]
            [query-builder.csv :as csv]))

(def movies
  {:schema [[:title :text] [:year :integer] [:rating :decimal]]
   :records [{:title "First" :year 2020 :rating 8.0M}
             {:title "Second" :year 2021 :rating 9.25M}]})

(deftest empty-query-preserves-records-and-order
  (is (= {:stages [] :terminal nil} (core/query)))
  (is (= (core/query) (core/parse " \t ")))
  (is (= (:records movies) (core/execute (core/query) movies))))

(deftest parser-and-builder-share-the-same-ast
  (let [base (core/where (core/query) [:and [:= :genre "drama"] [:>= :rating 8]])
        query (-> base
                  (core/order-by :rating :desc)
                  (core/limit 1)
                  (core/select [:title :rating]))]
    (is (= {:stages [[:where [:and [:= :genre "drama"] [:>= :rating 8]]]
                     [:order-by :rating :desc]
                     [:limit 1]
                     [:select [:title :rating]]]
            :terminal nil}
           query))
    (is (= query
           (core/parse
            "where genre = \"drama\" and rating >= 8 | order by rating desc | limit 1 | select title, rating"))))
  (is (= (core/where (core/query) [:= :rating 8.0])
         (core/parse "where rating = 8.0")))
  (is (= {:stages [] :terminal nil}
         (core/parse " \t "))))

(deftest builder-derivations-are-independent
  (let [base (core/where (core/query) [:>= :rating 8])
        first-query (-> base
                        (core/order-by :year :asc)
                        (core/limit 1)
                        (core/select [:title]))
        second-query (-> base
                         (core/order-by :year :desc)
                         (core/limit 2)
                         (core/select [:title]))]
    (is (= [{:title "First"}] (core/execute first-query movies)))
    (is (= [{:title "Second"} {:title "First"}]
           (core/execute second-query movies)))
    (is (= [[:where [:>= :rating 8]]] (:stages base)))))

(deftest builder-is-infallible-and-execution-refuses-continuations
  (let [base (core/select (core/query) [:title])
        derived (core/where base [:= :title "First"])]
    (is (= {:stages [[:select [:title]]] :terminal nil} base))
    (is (= {:stages [[:select [:title]] [:where [:= :title "First"]]]
            :terminal nil}
           derived))
    (is (not (contains? derived :errors)))
    (is (seq (:errors (core/execute derived movies))))
    (is (seq (:errors (core/execute (core/limit derived 1) movies)))))
  (let [base (core/parse "count")
        derived (core/order-by base :year :asc)]
    (is (= {:stages [] :terminal [:count]} base))
    (is (not (contains? derived :errors)))
    (is (seq (:errors (core/execute derived movies))))
    (is (seq (:errors (core/execute (core/limit derived 1) movies)))))
  (let [base (core/parse "group by year with count")
        derived (core/limit base 1)]
    (is (= {:stages [] :terminal [:group-by :year [:count]]} base))
    (is (seq (:errors (core/execute derived movies))))
    (is (seq (:errors (core/execute (core/order-by derived :rating :desc)
                                    movies)))))
  (let [base (core/parse "sum rating")
        derived (core/where base [:= :rating 8])]
    (is (seq (:errors (core/execute derived movies))))
    (is (seq (:errors (core/execute (core/limit derived 1) movies)))))
  (is (thrown? clojure.lang.ExceptionInfo
               (core/parse "count | limit 1"))))

(deftest builder-never-validates-and-execution-names-unknown-nodes
  (let [derived (core/where (core/query) [:divide :year 2])]
    (is (= {:stages [[:where [:divide :year 2]]] :terminal nil} derived))
    (is (not (contains? derived :errors)))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"divide"
                          (core/execute derived movies)))))

(deftest commands-and-csv-accept-complementary-conventions
  (let [data (csv/csv->data
              (str "code:text;_year-2:integer;value:decimal\r\n"
                   " x,| (y) ; 2 ; 8.5\r\n"))]
    (is (= [{:code " x,| (y) " :_year-2 2 :value 8.5M}]
           (:records data)))
    (is (= [{:code " x,| (y) "}]
           (core/execute (core/parse "where code = \" x,| (y) \" | select code")
                         data)))
    (is (= 0M (core/execute (core/parse "limit 0 | sum value") data)))
    (is (= [{:code " x,| (y) "}]
           (core/execute (core/parse "  \t where code = \" x,| (y) \" |\tselect code \t")
                         data)))
    (is (= 0.00M (core/execute (core/parse "limit 0 | avg value") data)))
    (is (seq (:errors (core/execute (core/limit (core/query) 0.5) data))))))
