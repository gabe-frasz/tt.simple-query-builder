(ns query-builder.compiler)

(def ^:private operators #{:= :!= :< :<= :> :>=})
(def ^:private numeric-types #{:inteiro :decimal})
(def ^:private aggregation-types #{:contar :soma :media})

(defn- schema->map [schema]
  (into {} schema))

(defn- field-type [schema field]
  (get schema field))

(defn- field-name [field]
  (if (keyword? field) (name field) (str field)))

(defn- field-error [schema field]
  (when-not (contains? schema field)
    [(str "campo inexistente: " (field-name field))]))

(defn- literal-type [literal]
  (cond
    (string? literal) :texto
    (instance? java.math.BigDecimal literal) :decimal
    (integer? literal) :inteiro
    (number? literal) :decimal
    :else :incompativel))

(defn- literal-description [literal-kind]
  (if (= :incompativel literal-kind)
    "valor incompativel"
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
       [(str "operador de comparacao desconhecido: " operator)])
     (field-error schema field)
     (when (and (contains? schema field) (not compatible?))
       [(str "comparacao entre " (name field-kind) " e "
             (literal-description literal-kind)
             " no campo " (field-name field))]))))

(defn- numeric-errors [schema field]
  (let [field-kind (field-type schema field)]
    (concat
     (field-error schema field)
     (when (and (contains? schema field)
                (not (contains? numeric-types field-kind)))
       [(str "agregacao numerica exige numero no campo " (field-name field))]))))

(declare expression-errors)

(defn- expression-errors [expression]
  (let [[type & args] expression
        n (count args)]
    (case type
      :e (if (and (= n 2) (every? vector? args))
           (mapcat expression-errors args)
           ["forma invalida para e"])
      :ou (if (and (= n 2) (every? vector? args))
            (mapcat expression-errors args)
            ["forma invalida para ou"])
      :nao (if (and (= n 1) (vector? (first args)))
             (expression-errors (first args))
             ["forma invalida para nao"])
      (:= :!= :< :<= :> :>=)
      (if (and (= n 2)
               (keyword? (first args))
               (or (string? (second args)) (number? (second args))))
        []
        [(str "forma invalida para comparacao " type)])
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
      :e
      (let [[a b] args
            left (compile-expression a schema)
            right (compile-expression b schema)
            errors (vec (concat (:erros left) (:erros right)))]
        (if (seq errors)
          {:erros errors}
          {:function (fn [record]
                       (and ((:function left) record)
                            ((:function right) record)))
           :erros []}))

      :ou
      (let [[a b] args
            left (compile-expression a schema)
            right (compile-expression b schema)
            errors (vec (concat (:erros left) (:erros right)))]
        (if (seq errors)
          {:erros errors}
          {:function (fn [record]
                       (or ((:function left) record)
                           ((:function right) record)))
           :erros []}))

      :nao
      (let [compiled (compile-expression (first args) schema)]
        (if (seq (:erros compiled))
          {:erros (vec (:erros compiled))}
          {:function (complement (:function compiled)) :erros []}))

      (:= :!= :< :<= :> :>=)
      (let [[field literal] args
            errors (comparison-errors schema type field literal)]
        (if (seq errors)
          {:erros (vec errors)}
          {:function (partial comparison-predicate
                              (comparison-compiler type)
                              field
                              (if (number? literal) (bigdec literal) literal))
           :erros []})))))

(defn- project [fields records]
  (map #(select-keys % fields) records))

(defn- sort-records [field comparator records]
  (sort-by #(get % field) comparator records))

(defn- stage-errors [stage]
  (let [[type & args] stage
        n (count args)]
    (case type
      :onde (if (and (= n 1) (vector? (first args)))
              (expression-errors (first args))
              ["forma invalida para onde"])
      :ordenar-por (when-not (and (= n 2) (keyword? (first args)))
                     ["forma invalida para ordenar-por"])
      :limitar (when-not (= n 1) ["forma invalida para limitar"])
      :selecionar (when-not (and (= n 1)
                                 (vector? (first args))
                                 (seq (first args))
                                 (every? keyword? (first args)))
                    ["forma invalida para selecionar"])
      nil)))

(defn- compile-stage [stage schema]
  (let [[type & args] stage]
    (case type
      :onde
      (let [compiled (compile-expression (first args) schema)]
        (if (seq (:erros compiled))
          {:erros (:erros compiled)}
          {:function (partial filter (:function compiled)) :erros []}))

      :ordenar-por
      (let [[field order] args
            errors (field-error schema field)
            comparator (case order
                         :asc compare-values
                         :desc (fn [a b] (compare-values b a))
                         nil)]
        (cond
          (seq errors) {:erros (vec errors)}
          comparator {:function (partial sort-records field comparator) :erros []}
          :else {:erros [(str "ordem desconhecida: " order)]}))

      :limitar
      (let [amount (first args)]
        (if (and (integer? amount) (not (neg? amount)))
          {:function (partial take amount) :erros []}
          {:erros ["limite deve ser um inteiro nao negativo"]}))

      :selecionar
      (let [fields (first args)
            errors (vec (mapcat #(field-error schema %) fields))]
        (if (seq errors)
          {:erros errors}
          {:function (partial project fields) :erros []})))))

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
      :contar (when-not (zero? n) ["contar nao recebe campos"])
      (:soma :media) (when-not (and (= n 1) (keyword? (first args)))
                       [(str "forma invalida para " type)])
      [(str "agregacao desconhecida: " type)])))

(defn- compile-aggregation [aggregation schema]
  (let [[type field] aggregation]
    (case type
      :contar {:function reduce-count :erros []}
      :soma (let [errors (numeric-errors schema field)]
              (if (seq errors)
                {:erros (vec errors)}
                {:function (partial reduce-sum field (field-zero schema field))
                 :erros []}))
      :media (let [errors (numeric-errors schema field)]
               (if (seq errors)
                 {:erros (vec errors)}
                 {:function (partial reduce-average field)
                  :erros []})))))

(declare compile-grouping)

(defn- compile-terminal [terminal schema]
  (let [[type field & args] terminal]
    (case type
      (:contar :soma :media) (compile-aggregation terminal schema)
      :agrupar-por
      (let [aggregation (first args)
            shape-errors (when-not (and (= 1 (count args))
                                        (keyword? field))
                           ["forma invalida para agrupar-por"])]
        (when-not (contains? aggregation-types (first aggregation))
          (throw (IllegalArgumentException.
                  (str "No matching clause: " (first aggregation)))))
        (case (first aggregation)
          (:contar :soma :media)
          (compile-grouping field aggregation schema shape-errors))))))

(defn- compile-grouping [field aggregation schema shape-errors]
  (let [compiled-aggregation (compile-aggregation aggregation schema)
        errors (vec (concat shape-errors
                            (field-error schema field)
                            (:erros compiled-aggregation)))]
    (if (seq errors)
      {:erros errors}
      {:function (fn [records]
                   (->> (group-by #(get % field) records)
                        (map (fn [[key group]]
                               [key ((:function compiled-aggregation) group)]))
                        (sort-by first compare-values)
                        vec))
       :erros []})))

(defn- validate-finalization [stages]
  (let [final-index (first
                     (keep-indexed
                      (fn [index stage]
                        (let [type (first stage)
                              ends? (or (= :selecionar type)
                                        (and (< index (dec (count stages)))
                                             (contains? #{:contar :soma :media :agrupar-por}
                                                        type)))]
                          (when ends? index)))
                      stages))]
    (when (and (some? final-index)
               (< final-index (dec (count stages))))
      [(if (= :selecionar (first (nth stages final-index)))
         "elemento apos a projecao da consulta"
         "elemento apos a finalizacao da consulta")])))

(defn- stage-shape-errors [stages]
  (mapcat (fn [stage]
            (if-not (vector? stage)
              [(str "estagio invalido: " stage)]
              (case (first stage)
                (:onde :ordenar-por :limitar :selecionar) (stage-errors stage)
                nil)))
          stages))

(defn- expression-usage-errors [stages]
  (mapcat (fn [stage]
            (when (and (vector? stage) (= :onde (first stage)))
              (expression-errors (second stage))))
          stages))

(defn- terminal-errors [terminal]
  (when (some? terminal)
    (if-not (vector? terminal)
      ["terminal deve ser vetor"]
      (let [[type field aggregation] terminal]
        (case type
          (:contar :soma :media) (aggregation-errors terminal)
          :agrupar-por
          (concat (when-not (and (= 3 (count terminal))
                                 (keyword? field)
                                 (vector? aggregation))
                    ["forma invalida para agrupar-por"])
                  (when (vector? aggregation)
                    (aggregation-errors aggregation)))
          nil)))))

(defn- validate-shapes [query]
  (let [stages (:estagios query)
        terminal (:terminal query)]
    (vec (concat (:erros query)
                 (stage-shape-errors stages)
                 (expression-usage-errors stages)
                 (validate-finalization stages)
                 (when (and (some? terminal)
                            (some #(and (vector? %) (= :selecionar (first %))) stages))
                   ["consulta nao pode ter projecao e terminal ao mesmo tempo"])
                 (terminal-errors terminal)))))

(defn compilar-consulta
  "Validates and compiles the query before applying functions to the records."
  [query data]
  (if-not (and (map? query)
               (= #{:estagios :terminal} (set (keys query)))
               (vector? (:estagios query))
               (or (nil? (:terminal query)) (vector? (:terminal query))))
    {:erros ["consulta invalida: esperava :estagios e :terminal"]}
    (let [schema (schema->map (:esquema data))
          errors (validate-shapes query)
          compiled (mapv #(compile-stage % schema) (:estagios query))
          compiled-terminal (when (some? (:terminal query))
                              (compile-terminal (:terminal query) schema))
          errors (vec (concat errors
                              (mapcat :erros compiled)
                              (:erros compiled-terminal)))]
      (if (seq errors)
        {:erros errors}
        {:pipeline (reduce (fn [before after] (comp after before))
                           identity
                           (map :function compiled))
         :terminal-fn (:function compiled-terminal)
         :has-terminal? (some? (:terminal query))}))))
