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
      (syntax-error "unterminated quoted text")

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
               (syntax-error "unknown operator")

               :else
               (str character))]
    (when-not (contains? comparisons text)
      (syntax-error (str "unknown operator: " text)))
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
            (syntax-error "inline quotes are not supported in text"))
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
      (syntax-error (str "field expected" (when context (str " " context)))))))

(defn- expect-word [tokens expected context]
  (if (word? (first tokens) expected)
    (next tokens)
    (syntax-error (str "expected '" expected "' " context))))

(defn- number [text]
  (cond
    (re-matches decimal-pattern text)
    (try
      [(Double/parseDouble text) :decimal]
      (catch NumberFormatException _
        (syntax-error (str "invalid number: " text))))

    (re-matches integer-pattern text)
    (try
      [(Long/parseLong text) :integer]
      (catch NumberFormatException _
        (try
          [(java.math.BigInteger. text) :integer]
          (catch NumberFormatException _
            (syntax-error (str "invalid number: " text))))))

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
      (syntax-error "literal expected (number or quoted text)"))))

(declare or-expression)

(defn- comparison [tokens]
  (let [[name after-field] (field tokens nil)
        operator (first after-field)
        op (when (= :operator (first operator)) (second operator))]
    (when-not op
      (syntax-error (str "comparison operator expected"
                         (when-let [value (second operator)]
                           (str ": " value)))))
    (when (and (= :word (first operator))
               (contains? #{"and" "or"} (second operator)))
      (syntax-error "missing literal before logical operator"))
    (let [[value remaining] (literal (next after-field))]
      [[op name value] remaining])))

(defn- unary-expression [tokens]
  (cond
    (word? (first tokens) "not")
    (let [[expression remaining] (unary-expression (next tokens))]
      [[:not expression] remaining])

    (= :open-paren (first (first tokens)))
    (let [[expression remaining] (or-expression (next tokens))]
      (when-not (= :close-paren (first (first remaining)))
        (syntax-error "unclosed parenthesis"))
      [expression (next remaining)])

    :else
    (comparison tokens)))

(defn- and-expression-tail [left tokens]
  (loop [expression left
         remaining tokens]
    (if (word? (first remaining) "and")
      (let [[right after] (unary-expression (next remaining))]
        (recur [:and expression right] after))
      [expression remaining])))

(defn- and-expression [tokens]
  (let [[left remaining] (unary-expression tokens)]
    (and-expression-tail left remaining)))

(defn- or-expression-tail [left tokens]
  (loop [expression left
         remaining tokens]
    (if (word? (first remaining) "or")
      (let [[right after] (and-expression (next remaining))]
        (recur [:or expression right] after))
      [expression remaining])))

(defn- or-expression [tokens]
  (let [[left remaining] (and-expression tokens)]
    (or-expression-tail left remaining)))

(defn- fields [tokens]
  (let [[first-field remaining] (field tokens "after select")]
    (loop [result [first-field]
           remaining-tokens remaining]
      (if (= :comma (first (first remaining-tokens)))
        (let [[next-field after] (field (next remaining-tokens) "after comma")]
          (recur (conj result next-field) after))
        [result remaining-tokens]))))

(defn- aggregation [tokens]
  (cond
    (word? (first tokens) "count")
    [[:count] (next tokens)]

    (word? (first tokens) "sum")
    (let [[name remaining] (field (next tokens) "after sum")]
      [[:sum name] remaining])

    (word? (first tokens) "avg")
    (let [[name remaining] (field (next tokens) "after avg")]
      [[:avg name] remaining])

    :else
    (syntax-error "aggregation expected: count, sum or avg")))

(defn- element [tokens]
  (when-not (first tokens)
    (syntax-error "empty stage"))
  (cond
    (and (#{:close-paren :open-paren :comma} (first (first tokens))))
    (syntax-error "malformed expression")

    (word? (first tokens) "where")
    (let [[expr remaining] (or-expression (next tokens))]
      [:stage [:where expr] remaining])

    (word? (first tokens) "order")
    (let [after-by (expect-word (next tokens) "by" "after order")
          [name remaining] (field after-by "after order by")
          _ (when (and (first remaining)
                       (not (#{:pipe} (first (first remaining))))
                       (not (word? (first remaining) "desc")))
              (syntax-error "unexpected token after order by"))
          descending? (word? (first remaining) "desc")
          remaining (if descending? (next remaining) remaining)]
      [:stage [:order-by name (if descending? :desc :asc)] remaining])

    (word? (first tokens) "limit")
    (let [token (first (next tokens))
          result (when (= :word (first token)) (number (second token)))
          value (when (= :integer (second result)) (first result))]
      (when-not (some? value)
        (syntax-error "number expected after limit"))
      [:stage [:limit value] (nnext tokens)])

    (word? (first tokens) "select")
    (let [[names remaining] (fields (next tokens))]
      [:projection [:select names] remaining])

    (word? (first tokens) "count")
    [:terminal [:count] (next tokens)]

    (word? (first tokens) "sum")
    (let [[name remaining] (field (next tokens) "after sum")]
      [:terminal [:sum name] remaining])

    (word? (first tokens) "avg")
    (let [[name remaining] (field (next tokens) "after avg")]
      [:terminal [:avg name] remaining])

    (word? (first tokens) "group")
    (let [after-by (expect-word (next tokens) "by" "after group")
          [name after-field] (field after-by "after group by")
          after-with (expect-word after-field "with" "after the grouping field")
          [aggregation remaining] (aggregation after-with)]
      [:terminal [:group-by name aggregation] remaining])

    :else
    (syntax-error (str "unknown stage: " (second (first tokens))))))

(defn- pipeline [tokens stages]
  (when (= :pipe (first (first tokens)))
    (syntax-error "empty stage after pipe"))
  (let [[type node remaining] (element tokens)]
    (when-not (= :pipe (first (first remaining)))
      (when-let [extra (first remaining)]
        (when-not (= :close-paren (first extra))
          (syntax-error "excess tokens after element"))))
    (case type
      :stage
      (if (empty? remaining)
        {:stages (conj stages node) :terminal nil}
        (if (= :pipe (first (first remaining)))
          (let [after-pipe (next remaining)]
            (when-not (seq after-pipe)
              (syntax-error "empty stage after pipe"))
            (pipeline after-pipe (conj stages node)))
          (syntax-error "excess tokens after stage")))

      :projection
      (if (empty? remaining)
        {:stages (conj stages node) :terminal nil}
        (syntax-error "select must be the last element"))

      :terminal
      (if (empty? remaining)
        {:stages stages :terminal node}
        (syntax-error "terminal element must be last")))))

(defn parse
  "Parses query text and returns a pure data AST."
  [text]
  (let [text (str/trim (or text ""))
        tokens (tokenize text)]
    (if (empty? tokens)
      {:stages [] :terminal nil}
      (pipeline tokens []))))
