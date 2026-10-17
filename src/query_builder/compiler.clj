(ns query-builder.compiler)

(def ^:private operators #{:= :!= :< :<= :> :>=})
(def ^:private numeric-types #{:integer :decimal})
(def ^:private aggregation-types #{:count :sum :avg})

(defn- schema->map [schema]
  (into {} schema))

(defn- field-type [schema field]
  (get schema field))

(defn- field-name [field]
  (if (keyword? field) (name field) (str field)))

(defn- field-error [schema field]
  (when-not (contains? schema field)
    [(str "unknown field: " (field-name field))]))

(defn- literal-type [literal]
  (cond
    (string? literal) :text
    (instance? java.math.BigDecimal literal) :decimal
    (integer? literal) :integer
    (number? literal) :decimal
    :else :incompatible))

(defn- literal-description [literal-kind]
  (if (= :incompatible literal-kind)
    "incompatible value"
    (name literal-kind)))

(defn- compare-values [left right]
  (if (and (number? left) (number? right))
    (compare (bigdec left) (bigdec right))
    (compare left right)))

(defn- comparison-errors [schema operator field literal]
  (let [field-kind (field-type schema field)
        literal-kind (literal-type literal)
        compatible? (or (and (contains? numeric-types field-kind)
                             (contains? numeric-types literal-kind))
                        (= field-kind literal-kind))]
    (concat
     (when-not (contains? operators operator)
       [(str "unknown comparison operator: " operator)])
     (field-error schema field)
     (when (and (contains? schema field) (not compatible?))
       [(str "comparison between " (name field-kind) " and "
             (literal-description literal-kind)
             " in field " (field-name field))]))))

(defn- numeric-errors [schema field]
  (let [field-kind (field-type schema field)]
    (concat
     (field-error schema field)
     (when (and (contains? schema field)
                (not (contains? numeric-types field-kind)))
       [(str "numeric aggregation requires a number in field " (field-name field))]))))

(declare expression-errors)

(defn- expression-errors [expression]
  (let [[type & args] expression
        n (count args)]
    (case type
      :and (if (and (= n 2) (every? vector? args))
             (mapcat expression-errors args)
             ["invalid form for and"])
      :or (if (and (= n 2) (every? vector? args))
            (mapcat expression-errors args)
            ["invalid form for or"])
      :not (if (and (= n 1) (vector? (first args)))
             (expression-errors (first args))
             ["invalid form for not"])
      (:= :!= :< :<= :> :>=)
      (if (and (= n 2)
               (keyword? (first args))
               (or (string? (second args)) (number? (second args))))
        []
        [(str "invalid form for comparison " type)])
      nil)))

(defn- comparison-predicate [operator field literal record]
  (operator (get record field) literal))

(defn- comparison-compiler [operator]
  (case operator
    := (fn [a b] (zero? (compare-values a b)))
    :!= (fn [a b] (not (zero? (compare-values a b))))
    :< (fn [a b] (neg? (compare-values a b)))
    :<= (fn [a b] (not (pos? (compare-values a b))))
    :> (fn [a b] (pos? (compare-values a b)))
    :>= (fn [a b] (not (neg? (compare-values a b))))))

(defn- compile-expression [expression schema]
  (let [[type & args] expression]
    (case type
      :and
      (let [[a b] args
            left (compile-expression a schema)
            right (compile-expression b schema)
            errors (vec (concat (:errors left) (:errors right)))]
        (if (seq errors)
          {:errors errors}
          {:function (fn [record]
                       (and ((:function left) record)
                            ((:function right) record)))
           :errors []}))

      :or
      (let [[a b] args
            left (compile-expression a schema)
            right (compile-expression b schema)
            errors (vec (concat (:errors left) (:errors right)))]
        (if (seq errors)
          {:errors errors}
          {:function (fn [record]
                       (or ((:function left) record)
                           ((:function right) record)))
           :errors []}))

      :not
      (let [compiled (compile-expression (first args) schema)]
        (if (seq (:errors compiled))
          {:errors (vec (:errors compiled))}
          {:function (complement (:function compiled)) :errors []}))

      (:= :!= :< :<= :> :>=)
      (let [[field literal] args
            errors (comparison-errors schema type field literal)]
        (if (seq errors)
          {:errors (vec errors)}
          {:function (partial comparison-predicate
                              (comparison-compiler type)
                              field
                              (if (number? literal) (bigdec literal) literal))
           :errors []})))))

(defn- project [fields records]
  (map #(select-keys % fields) records))

(defn- sort-records [field comparator records]
  (sort-by #(get % field) comparator records))

(defn- stage-errors [stage]
  (let [[type & args] stage
        n (count args)]
    (case type
      :where (if (and (= n 1) (vector? (first args)))
               (expression-errors (first args))
               ["invalid form for where"])
      :order-by (when-not (and (= n 2) (keyword? (first args)))
                  ["invalid form for order-by"])
      :limit (when-not (= n 1) ["invalid form for limit"])
      :select (when-not (and (= n 1)
                             (vector? (first args))
                             (seq (first args))
                             (every? keyword? (first args)))
                ["invalid form for select"])
      nil)))

(defn- compile-stage [stage schema]
  (let [[type & args] stage]
    (case type
      :where
      (let [compiled (compile-expression (first args) schema)]
        (if (seq (:errors compiled))
          {:errors (:errors compiled)}
          {:function (partial filter (:function compiled)) :errors []}))

      :order-by
      (let [[field order] args
            errors (field-error schema field)
            comparator (case order
                         :asc compare-values
                         :desc (fn [a b] (compare-values b a))
                         nil)]
        (cond
          (seq errors) {:errors (vec errors)}
          comparator {:function (partial sort-records field comparator) :errors []}
          :else {:errors [(str "unknown order: " order)]}))

      :limit
      (let [amount (first args)]
        (if (and (integer? amount) (not (neg? amount)))
          {:function (partial take amount) :errors []}
          {:errors ["limit must be a non-negative integer"]}))

      :select
      (let [fields (first args)
            errors (vec (mapcat #(field-error schema %) fields))]
        (if (seq errors)
          {:errors errors}
          {:function (partial project fields) :errors []})))))

(defn- reduce-count [records]
  (reduce (fn [total _] (inc total)) 0 records))

(defn- reduce-sum [field zero records]
  (reduce (fn [total record]
            (+ total (get record field)))
          zero
          records))

(defn- reduce-average [field records]
  (let [[sum quantity]
        (reduce (fn [[total n] record]
                  [(+ total (get record field)) (inc n)])
                [0 0]
                records)]
    (if (zero? quantity)
      0.00M
      (.divide (bigdec sum) (bigdec quantity)
               java.math.MathContext/DECIMAL128))))

(defn- field-zero [schema field]
  (if (= :decimal (field-type schema field)) 0M 0))

(defn- aggregation-errors [aggregation]
  (let [[type & args] aggregation
        n (count args)]
    (case type
      :count (when-not (zero? n) ["count takes no fields"])
      (:sum :avg) (when-not (and (= n 1) (keyword? (first args)))
                    [(str "invalid form for " type)])
      [(str "unknown aggregation: " type)])))

(defn- compile-aggregation [aggregation schema]
  (let [[type field] aggregation]
    (case type
      :count {:function reduce-count :errors []}
      :sum (let [errors (numeric-errors schema field)]
             (if (seq errors)
               {:errors (vec errors)}
               {:function (partial reduce-sum field (field-zero schema field))
                :errors []}))
      :avg (let [errors (numeric-errors schema field)]
             (if (seq errors)
               {:errors (vec errors)}
               {:function (partial reduce-average field)
                :errors []})))))

(declare compile-grouping)

(defn- compile-terminal [terminal schema]
  (let [[type field & args] terminal]
    (case type
      (:count :sum :avg) (compile-aggregation terminal schema)
      :group-by
      (let [aggregation (first args)
            shape-errors (when-not (and (= 1 (count args))
                                        (keyword? field))
                           ["invalid form for group-by"])]
        (when-not (contains? aggregation-types (first aggregation))
          (throw (IllegalArgumentException.
                  (str "No matching clause: " (first aggregation)))))
        (case (first aggregation)
          (:count :sum :avg)
          (compile-grouping field aggregation schema shape-errors))))))

(defn- compile-grouping [field aggregation schema shape-errors]
  (let [compiled-aggregation (compile-aggregation aggregation schema)
        errors (vec (concat shape-errors
                            (field-error schema field)
                            (:errors compiled-aggregation)))]
    (if (seq errors)
      {:errors errors}
      {:function (fn [records]
                   (->> (group-by #(get % field) records)
                        (map (fn [[key group]]
                               [key ((:function compiled-aggregation) group)]))
                        (sort-by first compare-values)
                        vec))
       :errors []})))

(defn- validate-finalization [stages]
  (let [final-index (first
                     (keep-indexed
                      (fn [index stage]
                        (let [type (first stage)
                              ends? (or (= :select type)
                                        (and (< index (dec (count stages)))
                                             (contains? #{:count :sum :avg :group-by}
                                                        type)))]
                          (when ends? index)))
                      stages))]
    (when (and (some? final-index)
               (< final-index (dec (count stages))))
      [(if (= :select (first (nth stages final-index)))
         "element after query projection"
         "element after query finalization")])))

(defn- stage-shape-errors [stages]
  (mapcat (fn [stage]
            (if-not (vector? stage)
              [(str "invalid stage: " stage)]
              (case (first stage)
                (:where :order-by :limit :select) (stage-errors stage)
                nil)))
          stages))

(defn- expression-usage-errors [stages]
  (mapcat (fn [stage]
            (when (and (vector? stage) (= :where (first stage)))
              (expression-errors (second stage))))
          stages))

(defn- terminal-errors [terminal]
  (when (some? terminal)
    (if-not (vector? terminal)
      ["terminal must be a vector"]
      (let [[type field aggregation] terminal]
        (case type
          (:count :sum :avg) (aggregation-errors terminal)
          :group-by
          (concat (when-not (and (= 3 (count terminal))
                                 (keyword? field)
                                 (vector? aggregation))
                    ["invalid form for group-by"])
                  (when (vector? aggregation)
                    (aggregation-errors aggregation)))
          nil)))))

(defn- validate-shapes [query]
  (let [stages (:stages query)
        terminal (:terminal query)]
    (vec (concat (:errors query)
                 (stage-shape-errors stages)
                 (expression-usage-errors stages)
                 (validate-finalization stages)
                 (when (and (some? terminal)
                            (some #(and (vector? %) (= :select (first %))) stages))
                   ["query cannot have both projection and terminal"])
                 (terminal-errors terminal)))))

(defn compile-query
  "Validates and compiles the query before applying functions to the records."
  [query data]
  (if-not (and (map? query)
               (= #{:stages :terminal} (set (keys query)))
               (vector? (:stages query))
               (or (nil? (:terminal query)) (vector? (:terminal query))))
    {:errors ["invalid query: expected :stages and :terminal"]}
    (let [schema (schema->map (:schema data))
          errors (validate-shapes query)
          compiled (mapv #(compile-stage % schema) (:stages query))
          compiled-terminal (when (some? (:terminal query))
                              (compile-terminal (:terminal query) schema))
          errors (vec (concat errors
                              (mapcat :errors compiled)
                              (:errors compiled-terminal)))]
      (if (seq errors)
        {:errors errors}
        {:pipeline (reduce (fn [before after] (comp after before))
                           identity
                           (map :function compiled))
         :terminal-fn (:function compiled-terminal)
         :has-terminal? (some? (:terminal query))}))))
