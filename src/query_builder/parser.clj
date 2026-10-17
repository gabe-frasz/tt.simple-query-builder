(ns query-builder.parser
  (:require [clojure.string :as str]))

(def ^:private comparisons
  {"=" := "!=" :!= "<" :< "<=" :<= ">" :> ">=" :>=})
(def ^:private punctuation-symbols
  {\| :pipe \( :open-paren \) :close-paren \, :comma})

(def ^:private integer-pattern #"[+-]?\d+")
(def ^:private decimal-pattern #"[+-]?(?:\d+\.\d*|\.\d+)(?:[eE][+-]?\d+)?")
(def ^:private identifier-pattern #"[\p{L}\p{N}_-]+")

(defn- syntax-error [message]
  (throw (ex-info message {:type :syntax})))

(defn- delimiter? [character]
  (or (Character/isWhitespace character)
      (contains? #{\| \( \) \, \" \= \! \< \>} character)))

(defn- read-word [characters]
  (loop [remaining characters
         accumulated []]
    (if (or (nil? (first remaining))
            (delimiter? (first remaining)))
      [[:word (apply str accumulated)] remaining]
      (recur (next remaining) (conj accumulated (first remaining))))))

(defn- read-text [characters]
  (loop [remaining characters
         accumulated []]
    (cond
      (nil? (first remaining))
      (syntax-error "texto entre aspas sem fechamento")

      (= \" (first remaining))
      [[:text (apply str accumulated)] (next remaining)]

      :else
      (recur (next remaining) (conj accumulated (first remaining))))))

(defn- read-operator [characters]
  (let [character (first characters)
        next-character (second characters)
        text (cond
               (and (#{\< \>} character) (= \= next-character))
               (str character next-character)

               (and (= \! character) (= \= next-character))
               "!="

               (= \! character)
               (syntax-error "operador desconhecido")

               :else
               (str character))]
    (when-not (contains? comparisons text)
      (syntax-error (str "operador desconhecido: " text)))
    [[:operator (get comparisons text)]
     (if (= 2 (count text)) (nnext characters) (next characters))]))

(defn- token [character remaining]
  (cond
    (= \" character)
    (read-text remaining)

    (contains? punctuation-symbols character)
    [[(get punctuation-symbols character) (str character)] (next remaining)]

    (contains? #{\= \! \< \>} character)
    (read-operator remaining)

    :else
    (read-word remaining)))

(defn- tokenize [text]
  (loop [remaining (seq text)
         tokens []]
    (if-let [character (first remaining)]
      (if (Character/isWhitespace character)
        (recur (next remaining) tokens)
        (let [[next-token after] (token character
                                        (if (= \" character)
                                          (next remaining)
                                          remaining))
              [type _] next-token]
          (when (and (= type :text)
                     (= \" (first after)))
            (syntax-error "aspas internas nao suportadas em textos"))
          (recur after (conj tokens next-token))))
      tokens)))

(defn- word? [token value]
  (and (= :word (first token)) (= value (second token))))

(defn- field [tokens context]
  (let [token (first tokens)
        name (second token)]
    (if (and (= :word (first token))
             (re-matches identifier-pattern name))
      [(keyword name) (next tokens)]
      (syntax-error (str "campo esperado" (when context (str " " context)))))))

(defn- expect-word [tokens expected context]
  (if (word? (first tokens) expected)
    (next tokens)
    (syntax-error (str "esperado '" expected "' " context))))

(defn- number [text]
  (cond
    (re-matches decimal-pattern text)
    (try
      [(Double/parseDouble text) :decimal]
      (catch NumberFormatException _
        (syntax-error (str "numero invalido: " text))))

    (re-matches integer-pattern text)
    (try
      [(Long/parseLong text) :inteiro]
      (catch NumberFormatException _
        (try
          [(java.math.BigInteger. text) :inteiro]
          (catch NumberFormatException _
            (syntax-error (str "numero invalido: " text))))))

    :else
    nil))

(defn- literal [tokens]
  (let [[type value] (first tokens)
        parsed-number (when (= type :word) (number value))]
    (cond
      (= type :text) [value (next tokens)]

      (some? parsed-number)
      [(first parsed-number) (next tokens)]

      :else
      (syntax-error "literal esperado (numero ou texto entre aspas)"))))

(declare or-expression)

(defn- comparison [tokens]
  (let [[name after-field] (field tokens nil)
        operator (first after-field)
        op (when (= :operator (first operator)) (second operator))]
    (when-not op
      (syntax-error (str "operador de comparacao esperado"
                         (when-let [value (second operator)]
                           (str ": " value)))))
    (when (and (= :word (first operator))
               (contains? #{"ou" "e"} (second operator)))
      (syntax-error "literal ausente antes de operador logico"))
    (let [[value remaining] (literal (next after-field))]
      [[op name value] remaining])))

(defn- unary-expression [tokens]
  (cond
    (word? (first tokens) "nao")
    (let [[expression remaining] (unary-expression (next tokens))]
      [[:nao expression] remaining])

    (= :open-paren (first (first tokens)))
    (let [[expression remaining] (or-expression (next tokens))]
      (when-not (= :close-paren (first (first remaining)))
        (syntax-error "parentese sem fechamento"))
      [expression (next remaining)])

    :else
    (comparison tokens)))

(defn- and-expression-tail [left tokens]
  (loop [expression left
         remaining tokens]
    (if (word? (first remaining) "e")
      (let [[right after] (unary-expression (next remaining))]
        (recur [:e expression right] after))
      [expression remaining])))

(defn- and-expression [tokens]
  (let [[left remaining] (unary-expression tokens)]
    (and-expression-tail left remaining)))

(defn- or-expression-tail [left tokens]
  (loop [expression left
         remaining tokens]
    (if (word? (first remaining) "ou")
      (let [[right after] (and-expression (next remaining))]
        (recur [:ou expression right] after))
      [expression remaining])))

(defn- or-expression [tokens]
  (let [[left remaining] (and-expression tokens)]
    (or-expression-tail left remaining)))

(defn- fields [tokens]
  (let [[first-field remaining] (field tokens "apos selecionar")]
    (loop [result [first-field]
           remaining-tokens remaining]
      (if (= :comma (first (first remaining-tokens)))
        (let [[next-field after] (field (next remaining-tokens) "apos virgula")]
          (recur (conj result next-field) after))
        [result remaining-tokens]))))

(defn- aggregation [tokens]
  (cond
    (word? (first tokens) "contar")
    [[:contar] (next tokens)]

    (word? (first tokens) "soma")
    (let [[name remaining] (field (next tokens) "apos soma")]
      [[:soma name] remaining])

    (word? (first tokens) "media")
    (let [[name remaining] (field (next tokens) "apos media")]
      [[:media name] remaining])

    :else
    (syntax-error "agregacao esperada: contar, soma ou media")))

(defn- element [tokens]
  (when-not (first tokens)
    (syntax-error "estagio vazio"))
  (cond
    (and (#{:close-paren :open-paren :comma} (first (first tokens))))
    (syntax-error "expressao malformada")

    (word? (first tokens) "onde")
    (let [[expr remaining] (or-expression (next tokens))]
      [:stage [:onde expr] remaining])

    (word? (first tokens) "ordenar")
    (let [after-por (expect-word (next tokens) "por" "apos ordenar")
          [name remaining] (field after-por "apos ordenar por")
          _ (when (and (first remaining)
                       (not (#{:pipe} (first (first remaining))))
                       (not (word? (first remaining) "desc")))
              (syntax-error "token inesperado apos ordenar por"))
          descending? (word? (first remaining) "desc")
          remaining (if descending? (next remaining) remaining)]
      [:stage [:ordenar-por name (if descending? :desc :asc)] remaining])

    (word? (first tokens) "limitar")
    (let [token (first (next tokens))
          result (when (= :word (first token)) (number (second token)))
          value (when (= :inteiro (second result)) (first result))]
      (when-not (some? value)
        (syntax-error "numero esperado apos limitar"))
      [:stage [:limitar value] (nnext tokens)])

    (word? (first tokens) "selecionar")
    (let [[names remaining] (fields (next tokens))]
      [:projection [:selecionar names] remaining])

    (word? (first tokens) "contar")
    [:terminal [:contar] (next tokens)]

    (word? (first tokens) "soma")
    (let [[name remaining] (field (next tokens) "apos soma")]
      [:terminal [:soma name] remaining])

    (word? (first tokens) "media")
    (let [[name remaining] (field (next tokens) "apos media")]
      [:terminal [:media name] remaining])

    (word? (first tokens) "agrupar")
    (let [after-por (expect-word (next tokens) "por" "apos agrupar")
          [name after-field] (field after-por "apos agrupar por")
          after-com (expect-word after-field "com" "apos o campo de agrupamento")
          [aggregation remaining] (aggregation after-com)]
      [:terminal [:agrupar-por name aggregation] remaining])

    :else
    (syntax-error (str "estagio desconhecido: " (second (first tokens))))))

(defn- pipeline [tokens stages]
  (when (= :pipe (first (first tokens)))
    (syntax-error "estagio vazio apos barra vertical"))
  (let [[type node remaining] (element tokens)]
    (when-not (= :pipe (first (first remaining)))
      (when-let [extra (first remaining)]
        (when-not (= :close-paren (first extra))
          (syntax-error "tokens excedentes apos elemento"))))
    (case type
      :stage
      (if (empty? remaining)
        {:estagios (conj stages node) :terminal nil}
        (if (= :pipe (first (first remaining)))
          (let [after-pipe (next remaining)]
            (when-not (seq after-pipe)
              (syntax-error "estagio vazio apos barra vertical"))
            (pipeline after-pipe (conj stages node)))
          (syntax-error "tokens excedentes apos estagio")))

      :projection
      (if (empty? remaining)
        {:estagios (conj stages node) :terminal nil}
        (syntax-error "selecionar deve ser o ultimo elemento"))

      :terminal
      (if (empty? remaining)
        {:estagios stages :terminal node}
        (syntax-error "elemento final deve ser o ultimo")))))

(defn analisar
  "Parses a query without the QUERY command and returns a pure data AST."
  [text]
  (let [text (str/trim (or text ""))
        tokens (tokenize text)]
    (if (empty? tokens)
      {:estagios [] :terminal nil}
      (pipeline tokens []))))
