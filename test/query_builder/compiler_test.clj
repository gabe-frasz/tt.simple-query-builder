(ns query-builder.compiler-test
  (:require [clojure.test :refer [deftest is]]
            [query-builder.core :as core]))

(def movies
  {:schema [[:title :text] [:year :integer] [:rating :decimal]]
   :records [{:title "First" :year 2020 :rating 8.0M}
             {:title "Second" :year 2021 :rating 9.25M}]})

(deftest filters-precedence-stable-sorting-limit-and-projection
  (let [data (assoc movies :records
                    [{:title "A" :year 2020 :rating 8M}
                     {:title "B" :year 2021 :rating 9M}
                     {:title "C" :year 2022 :rating 8M}])
        query (core/parse
               "where rating = 8 or rating = 9 and year < 2022 | order by rating desc | select title")]
    (is (= [{:title "B"} {:title "A"} {:title "C"}]
           (core/execute query data)))
    (is (= [{:title "A"} {:title "C"}]
           (core/execute
            (core/parse "where not rating > 8 | select title")
            data)))
    (is (= [{:title "A"} {:title "C"}]
           (core/execute
            (-> (core/query)
                (core/order-by :rating :asc)
                (core/limit 2)
                (core/select [:title]))
            data)))
    (is (= [{:title "Second" :year 2021 :rating 9.25M}]
           (vec (core/execute (core/parse "where rating > 8.1") movies))))))

(deftest integer-and-decimal-comparisons-are-numeric
  (is (= [{:title "First"} {:title "Second"}]
         (core/execute (core/parse "where year >= 2020.0 | select title")
                       movies)))
  (is (= [{:title "First"}]
         (core/execute (core/parse "where year = 2020.0 | select title")
                       movies)))
  (is (= [{:title "Second"}]
         (core/execute (core/parse "where rating >= 9 | select title")
                       movies)))
  (is (seq (:errors (core/execute (core/parse "limit -1") movies))))
  (is (seq (:errors (core/execute (core/limit (core/query) 0.5) movies))))
  (is (thrown? clojure.lang.ExceptionInfo
               (core/parse "limit 1.5")))
  (is (= [] (core/execute (core/parse "limit 0") movies))))

(deftest terminals-and-groupings-return-typed-values
  (is (= 2 (core/execute (core/parse "count") movies)))
  (is (= 17.25M (core/execute (core/parse "sum rating") movies)))
  (is (= 8.625M (core/execute (core/parse "avg rating") movies)))
  (is (= [[2020 8.0M] [2021 9.25M]]
         (core/execute (core/parse "group by year with avg rating") movies)))
  (is (= [[2020 1] [2021 1]]
         (core/execute (core/parse "group by year with count") movies)))
  (is (= [[2020 8.0M] [2021 9.25M]]
         (core/execute (core/parse "group by year with sum rating") movies)))
  (is (= [] (core/execute
             (core/parse "where year > 3000 | group by year with count")
             movies)))
  (is (= 0M (core/execute
             (core/parse "where year > 3000 | sum rating")
             movies)))
  (is (= 0.0M (core/execute
               (core/parse "where year > 3000 | avg rating")
               movies)))
  (is (= 0 (core/execute
            (core/parse "where year > 3000 | sum year")
            movies)))
  (is (seq (:errors (core/execute
                     {:stages [] :terminal [:group-by :year [:count :extra]]}
                     movies)))))

(deftest validation-precedes-record-consumption
  (let [data (assoc movies :records
                    (lazy-seq (throw (ex-info "records were consumed" {}))))
        result (core/execute (core/parse "where missing = 1 | limit 0") data)]
    (is (seq (:errors result)))
    (is (re-find #"missing" (first (:errors result)))))
  (let [result (core/execute
                (core/parse "where year = \"2020\"")
                (assoc movies :records []))]
    (is (seq (:errors result)))
    (is (re-find #"year" (first (:errors result)))))
  (let [result (core/execute
                (core/parse "where year = 1 or missing = 2")
                (assoc movies :records []))]
    (is (seq (:errors result)))
    (is (re-find #"missing" (first (:errors result)))))
  (is (seq (:errors
            (core/execute {:stages [[:select [:title]]
                                    [:where [:= :year 2020]]]
                           :terminal nil}
                          movies)))))

(deftest unknown-nodes-throw-ex-info-naming-the-node
  (is (thrown-with-msg? clojure.lang.ExceptionInfo #"fly"
                        (core/execute {:stages [[:fly 3]] :terminal nil}
                                      movies)))
  (is (thrown-with-msg? clojure.lang.ExceptionInfo #"plane"
                        (core/execute {:stages [] :terminal [:plane]} movies)))
  (is (thrown-with-msg? clojure.lang.ExceptionInfo #"divide"
                        (core/execute {:stages [[:where [:divide :year 2]]]
                                       :terminal nil}
                                      movies)))
  (is (thrown-with-msg? clojure.lang.ExceptionInfo #"add"
                        (core/execute {:stages []
                                       :terminal [:group-by :year [:add :year]]}
                                      movies))))

(deftest malformed-expression-nodes-report-a-single-reason
  (is (= ["invalid form for and"]
         (:errors (core/execute {:stages [[:where [:and 1 2]]] :terminal nil}
                                movies))))
  (is (= ["invalid form for not"]
         (:errors (core/execute {:stages [[:where [:not :year]]] :terminal nil}
                                movies))))
  (is (= ["invalid form for comparison ="]
         (:errors (core/execute {:stages [[:where [:= :year]]] :terminal nil}
                                movies))))
  (is (= ["invalid form for select"]
         (:errors (core/execute {:stages [[:select []]] :terminal nil}
                                movies)))))

(deftest invalid-queries-are-refused-before-execution
  (is (seq (:errors (core/execute
                     (core/where (core/select (core/query) [:title])
                                 [:= :title "First"])
                     movies))))
  (is (seq (:errors (core/execute
                     (core/order-by (core/parse "count") :year :asc)
                     movies))))
  (is (seq (:errors (core/execute
                     (core/limit (core/parse "group by genre with count") 1)
                     movies))))
  (is (seq (:errors (core/execute
                     (core/limit (core/parse "sum rating") 1)
                     movies))))
  (let [result (core/execute
                {:stages [[:select [:title]]
                          [:where [:= :year 2020]]]
                 :terminal nil}
                movies)]
    (is (re-find #"projection" (first (:errors result)))))
  (is (re-find #"title"
               (first (:errors (core/execute
                                (core/parse "sum title") movies))))))
