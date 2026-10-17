(ns query-builder.compiler)

(def ^:private numeric-types #{:integer :decimal})
(def ^:private terminal-types #{:count :sum :avg :group-by})

(defn- schema->map [schema]
  (into {} schema))

(defn- field-type [schema field]
  (get schema field))

(defn- plain-name [field]
  (if (keyword? field) (name field) (str field)))

(defn- field-error [schema field]
  (when-not (contains? schema field)
    [(str "unknown field: " (plain-name field))]))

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

(defn- comparison-errors [schema field literal]
  (let [field-kind (field-type schema field)
        literal-kind (literal-type literal)
        compatible? (or (and (contains? numeric-types field-kind)
                             (contains? numeric-types literal-kind))
                        (= field-kind literal-kind))]
    (concat
     (field-error schema field)
     (when (and (contains? schema field) (not compatible?))
       [(str "comparison between " (name field-kind) " and "
             (literal-description literal-kind)
             " in field " (plain-name field))]))))

(defn- numeric-errors [schema field]
  (let [field-kind (field-type schema field)]
    (concat
     (field-error schema field)
     (when (and (contains? schema field)
                (not (contains? numeric-types field-kind)))
       [(str "numeric aggregation requires a number in field " (plain-name field))]))))

(defn- comparison-predicate [operator field literal record]
  (operator (get record field) literal))

(defn- comparison-compiler [operator]
  (case operator
    := (fn [a b] (zero? (compare-values a b)))
    :!= (fn [a b] (not (zero? (compare-values a b))))
    :< (fn [a b] (neg? (compare-values a b)))
    :<= (fn [a b] (not (pos? (compare-values a b))))
    :> (fn [a b] (pos? (compare-values a b)))
    :>= (fn [a b] (not (neg? (compare-values a b))))
    (throw (ex-info (str "unknown comparison operator: " (plain-name operator))
                    {:node operator}))))

(declare compile-expression)

(defn- compile-logical [operator args schema]
  (let [[left right] args
        left (compile-expression left schema)
        right (compile-expression right schema)
        errors (vec (concat (:errors left) (:errors right)))]
    (if (seq errors)
      {:errors errors}
      {:function (if (= :and operator)
                   (fn [record]
                     (and ((:function left) record)
                          ((:function right) record)))
                   (fn [record]
                     (or ((:function left) record)
                         ((:function right) record))))})))

(defn- compile-comparison [operator args schema]
  (let [[field literal] args
        errors (vec (comparison-errors schema field literal))]
    (if (seq errors)
      {:errors errors}
      {:function (partial comparison-predicate
                          (comparison-compiler operator)
                          field
                          (if (number? literal) (bigdec literal) literal))})))

(defn- compile-expression [expression schema]
  (let [[type & args] expression]
    (case type
      (:and :or)
      (if (and (= 2 (count args)) (every? vector? args))
        (compile-logical type args schema)
        {:errors [(str "invalid form for " (name type))]})

      :not
      (if (and (= 1 (count args)) (vector? (first args)))
        (let [compiled (compile-expression (first args) schema)]
          (if (seq (:errors compiled))
            {:errors (vec (:errors compiled))}
            {:function (complement (:function compiled))}))
        {:errors ["invalid form for not"]})

      (:= :!= :< :<= :> :>=)
      (if (and (= 2 (count args))
               (keyword? (first args))
               (or (string? (second args)) (number? (second args))))
        (compile-comparison type args schema)
        {:errors [(str "invalid form for comparison " (name type))]})

      (throw (ex-info (str "unknown expression: " (plain-name type))
                      {:node expression})))))

(defn- project [fields records]
  (map #(select-keys % fields) records))

(defn- sort-records [field comparator records]
  (sort-by #(get % field) comparator records))

(defn- compile-stage [stage schema]
  (let [[type & args] stage]
    (case type
      :where
      (if (and (= 1 (count args)) (vector? (first args)))
        (let [compiled (compile-expression (first args) schema)]
          (if (seq (:errors compiled))
            {:errors (vec (:errors compiled))}
            {:function (partial filter (:function compiled))}))
        {:errors ["invalid form for where"]})

      :order-by
      (let [field (first args)
            order (second args)
            shape-errors (when-not (and (= 2 (count args)) (keyword? field))
                           ["invalid form for order-by"])
            errors (vec (concat shape-errors (field-error schema field)))]
        (cond
          (seq errors)
          {:errors errors}

          (= order :asc)
          {:function (partial sort-records field compare-values)}

          (= order :desc)
          {:function (partial sort-records field
                              (fn [left right]
                                (compare-values right left)))}

          :else
          {:errors [(str "unknown order: " (plain-name order))]}))

      :limit
      (let [amount (first args)]
        (if (and (= 1 (count args)) (integer? amount) (not (neg? amount)))
          {:function (partial take amount)}
          {:errors ["limit must be a non-negative integer"]}))

      :select
      (let [fields (first args)]
        (if (and (= 1 (count args))
                 (vector? fields)
                 (seq fields)
                 (every? keyword? fields))
          (let [errors (vec (mapcat #(field-error schema %) fields))]
            (if (seq errors)
              {:errors errors}
              {:function (partial project fields)}))
          {:errors ["invalid form for select"]}))

      (throw (ex-info (str "unknown stage: " (plain-name type))
                      {:node stage})))))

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

(defn- compile-aggregation [aggregation schema]
  (let [[type & args] aggregation]
    (case type
      :count
      (if (zero? (count args))
        {:function reduce-count}
        {:errors ["count takes no fields"]})

      (:sum :avg)
      (if (and (= 1 (count args)) (keyword? (first args)))
        (let [field (first args)
              errors (vec (numeric-errors schema field))]
          (if (seq errors)
            {:errors errors}
            {:function (if (= :sum type)
                         (partial reduce-sum field (field-zero schema field))
                         (partial reduce-average field))}))
        {:errors [(str "invalid form for " (name type))]})

      (throw (ex-info (str "unknown aggregation: " (plain-name type))
                      {:node aggregation})))))

(declare compile-grouping)

(defn- compile-terminal [terminal schema]
  (let [[type field & args] terminal]
    (case type
      (:count :sum :avg)
      (compile-aggregation terminal schema)

      :group-by
      (if (and (= 1 (count args)) (keyword? field) (vector? (first args)))
        (compile-grouping field (first args) schema)
        {:errors ["invalid form for group-by"]})

      (throw (ex-info (str "unknown terminal: " (plain-name type))
                      {:node terminal})))))

(defn- compile-grouping [field aggregation schema]
  (let [compiled (compile-aggregation aggregation schema)
        errors (vec (concat (field-error schema field) (:errors compiled)))]
    (if (seq errors)
      {:errors errors}
      {:function (fn [records]
                   (->> (group-by #(get % field) records)
                        (map (fn [[key group]]
                               [key ((:function compiled) group)]))
                        (sort-by first compare-values)
                        vec))})))

(defn- stage-structure-errors [stages]
  (mapcat (fn [stage]
            (when-not (vector? stage)
              [(str "invalid stage: " (plain-name stage))]))
          stages))

(defn- finalization-errors [stages]
  (let [final-index (first
                     (keep-indexed
                      (fn [index stage]
                        (when (vector? stage)
                          (let [type (first stage)
                                ends? (or (= :select type)
                                          (and (< index (dec (count stages)))
                                               (contains? terminal-types type)))]
                            (when ends? index))))
                      stages))]
    (when (and (some? final-index)
               (< final-index (dec (count stages))))
      [(if (= :select (first (nth stages final-index)))
         "element after query projection"
         "element after query finalization")])))

(defn- projection-and-terminal-error [query]
  (when (and (some? (:terminal query))
             (some #(and (vector? %) (= :select (first %))) (:stages query)))
    ["query cannot have both projection and terminal"]))

(defn- query-errors [query]
  (vec (concat (stage-structure-errors (:stages query))
               (finalization-errors (:stages query))
               (projection-and-terminal-error query))))

(defn compile-query
  "Validates and compiles the query before applying functions to the records."
  [query data]
  (if-not (and (map? query)
               (= #{:stages :terminal} (set (keys query)))
               (vector? (:stages query))
               (or (nil? (:terminal query)) (vector? (:terminal query))))
    {:errors ["invalid query: expected :stages and :terminal"]}
    (let [errors (query-errors query)]
      (if (seq errors)
        {:errors errors}
        (let [schema (schema->map (:schema data))
              compiled (mapv #(compile-stage % schema) (:stages query))
              compiled-terminal (when (some? (:terminal query))
                                  (compile-terminal (:terminal query) schema))
              errors (vec (concat (mapcat :errors compiled)
                                  (:errors compiled-terminal)))]
          (if (seq errors)
            {:errors errors}
            {:pipeline (reduce (fn [before after] (comp after before))
                               identity
                               (map :function compiled))
             :terminal-fn (:function compiled-terminal)
             :has-terminal? (some? (:terminal query))}))))))
