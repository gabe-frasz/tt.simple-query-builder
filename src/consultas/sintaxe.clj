(ns consultas.sintaxe
  (:require [clojure.string :as str]))

(def ^:private comparacoes
  {"=" := "!=" :!= "<" :< "<=" :<= ">" :> ">=" :>=})
(def ^:private simbolos-pontuacao
  {\| :barra \( :abre-paren \) :fecha-paren \, :virgula})

(def ^:private inteiro-pattern #"[+-]?\d+")
(def ^:private decimal-pattern #"[+-]?(?:\d+\.\d*|\.\d+)(?:[eE][+-]?\d+)?")
(def ^:private identificador-pattern #"[\p{L}\p{N}_-]+")

(defn- erro-sintaxe [mensagem]
  (throw (ex-info mensagem {:tipo :sintaxe})))

(defn- delimitador? [caractere]
  (or (Character/isWhitespace caractere)
      (contains? #{\| \( \) \, \" \= \! \< \>} caractere)))

(defn- ler-palavra [caracteres]
  (loop [restantes caracteres
         acumulado []]
    (if (or (nil? (first restantes))
            (delimitador? (first restantes)))
      [[:palavra (apply str acumulado)] restantes]
      (recur (next restantes) (conj acumulado (first restantes))))))

(defn- ler-texto [caracteres]
  (loop [restantes caracteres
         acumulado []]
    (cond
      (nil? (first restantes))
      (erro-sintaxe "texto entre aspas sem fechamento")

      (= \" (first restantes))
      [[:texto (apply str acumulado)] (next restantes)]

      :else
      (recur (next restantes) (conj acumulado (first restantes))))))

(defn- ler-operador [caracteres]
  (let [caractere (first caracteres)
        proximo (second caracteres)
        texto (cond
                (and (#{\< \>} caractere) (= \= proximo))
                (str caractere proximo)

                (and (= \! caractere) (= \= proximo))
                "!="

                (= \! caractere)
                (erro-sintaxe "operador desconhecido")

                :else
                (str caractere))]
    (when-not (contains? comparacoes texto)
      (erro-sintaxe (str "operador desconhecido: " texto)))
    [[:operador (get comparacoes texto)]
     (if (= 2 (count texto)) (nnext caracteres) (next caracteres))]))

(defn- token [caractere restantes]
  (cond
    (= \" caractere)
    (ler-texto restantes)

    (contains? simbolos-pontuacao caractere)
    [[(get simbolos-pontuacao caractere) (str caractere)] (next restantes)]

    (contains? #{\= \! \< \>} caractere)
    (ler-operador restantes)

    :else
    (ler-palavra restantes)))

(defn- tokenizar [texto]
  (loop [restantes (seq texto)
         tokens []]
    (if-let [caractere (first restantes)]
      (if (Character/isWhitespace caractere)
        (recur (next restantes) tokens)
        (let [[proximo-token depois] (token caractere
                                            (if (= \" caractere)
                                              (next restantes)
                                              restantes))
              [tipo _] proximo-token]
          (when (and (= tipo :texto)
                     (= \" (first depois)))
            (erro-sintaxe "aspas internas nao suportadas em textos"))
          (recur depois (conj tokens proximo-token))))
      tokens)))

(defn- palavra? [token valor]
  (and (= :palavra (first token)) (= valor (second token))))

(defn- campo [tokens contexto]
  (let [token (first tokens)
        nome (second token)]
    (if (and (= :palavra (first token))
             (re-matches identificador-pattern nome))
      [(keyword nome) (next tokens)]
      (erro-sintaxe (str "campo esperado" (when contexto (str " " contexto)))))))

(defn- exigir-palavra [tokens esperado contexto]
  (if (palavra? (first tokens) esperado)
    (next tokens)
    (erro-sintaxe (str "esperado '" esperado "' " contexto))))

(defn- numero [texto]
  (cond
    (re-matches decimal-pattern texto)
    (try
      [(Double/parseDouble texto) :decimal]
      (catch NumberFormatException _
        (erro-sintaxe (str "numero invalido: " texto))))

    (re-matches inteiro-pattern texto)
    (try
      [(Long/parseLong texto) :inteiro]
      (catch NumberFormatException _
        (try
          [(java.math.BigInteger. texto) :inteiro]
          (catch NumberFormatException _
            (erro-sintaxe (str "numero invalido: " texto))))))

    :else
    nil))

(defn- literal [tokens]
  (let [[tipo valor] (first tokens)
        numero-lido (when (= tipo :palavra) (numero valor))]
    (cond
      (= tipo :texto) [valor (next tokens)]

      (some? numero-lido)
      [(first numero-lido) (next tokens)]

      :else
      (erro-sintaxe "literal esperado (numero ou texto entre aspas)"))))

(declare expressao-ou)

(defn- comparacao [tokens]
  (let [[nome depois-campo] (campo tokens nil)
        operador (first depois-campo)
        op (when (= :operador (first operador)) (second operador))]
    (when-not op
      (erro-sintaxe (str "operador de comparacao esperado"
                         (when-let [valor (second operador)]
                           (str ": " valor)))))
    (when (and (= :palavra (first operador))
               (contains? #{"ou" "e"} (second operador)))
      (erro-sintaxe "literal ausente antes de operador logico"))
    (let [[valor restantes] (literal (next depois-campo))]
      [[op nome valor] restantes])))

(defn- expressao-unaria [tokens]
  (cond
    (palavra? (first tokens) "nao")
    (let [[expressao restantes] (expressao-unaria (next tokens))]
      [[:nao expressao] restantes])

    (= :abre-paren (first (first tokens)))
    (let [[expressao restantes] (expressao-ou (next tokens))]
      (when-not (= :fecha-paren (first (first restantes)))
        (erro-sintaxe "parentese sem fechamento"))
      [expressao (next restantes)])

    :else
    (comparacao tokens)))

(defn- expressao-e-cauda [esquerda tokens]
  (loop [expressao esquerda
         restantes tokens]
    (if (palavra? (first restantes) "e")
      (let [[direita depois] (expressao-unaria (next restantes))]
        (recur [:e expressao direita] depois))
      [expressao restantes])))

(defn- expressao-e [tokens]
  (let [[esquerda restantes] (expressao-unaria tokens)]
    (expressao-e-cauda esquerda restantes)))

(defn- expressao-ou-cauda [esquerda tokens]
  (loop [expressao esquerda
         restantes tokens]
    (if (palavra? (first restantes) "ou")
      (let [[direita depois] (expressao-e (next restantes))]
        (recur [:ou expressao direita] depois))
      [expressao restantes])))

(defn- expressao-ou [tokens]
  (let [[esquerda restantes] (expressao-e tokens)]
    (expressao-ou-cauda esquerda restantes)))

(defn- campos [tokens]
  (let [[primeiro restantes] (campo tokens "apos selecionar")]
    (loop [resultado [primeiro]
           tokens-restantes restantes]
      (if (= :virgula (first (first tokens-restantes)))
        (let [[proximo depois] (campo (next tokens-restantes) "apos virgula")]
          (recur (conj resultado proximo) depois))
        [resultado tokens-restantes]))))

(defn- agregacao [tokens]
  (cond
    (palavra? (first tokens) "contar")
    [[:contar] (next tokens)]

    (palavra? (first tokens) "soma")
    (let [[nome restantes] (campo (next tokens) "apos soma")]
      [[:soma nome] restantes])

    (palavra? (first tokens) "media")
    (let [[nome restantes] (campo (next tokens) "apos media")]
      [[:media nome] restantes])

    :else
    (erro-sintaxe "agregacao esperada: contar, soma ou media")))

(defn- elemento [tokens]
  (when-not (first tokens)
    (erro-sintaxe "estagio vazio"))
  (cond
    (and (#{:fecha-paren :abre-paren :virgula} (first (first tokens))))
    (erro-sintaxe "expressao malformada")

    (palavra? (first tokens) "onde")
    (let [[expr restantes] (expressao-ou (next tokens))]
      [:estagio [:onde expr] restantes])

    (palavra? (first tokens) "ordenar")
    (let [depois-por (exigir-palavra (next tokens) "por" "apos ordenar")
          [nome restantes] (campo depois-por "apos ordenar por")
          _ (when (and (first restantes)
                       (not (#{:barra} (first (first restantes))))
                       (not (palavra? (first restantes) "desc")))
              (erro-sintaxe "token inesperado apos ordenar por"))
          descendente? (palavra? (first restantes) "desc")
          restantes (if descendente? (next restantes) restantes)]
      [:estagio [:ordenar-por nome (if descendente? :desc :asc)] restantes])

    (palavra? (first tokens) "limitar")
    (let [token (first (next tokens))
          resultado (when (= :palavra (first token)) (numero (second token)))
          valor (when (= :inteiro (second resultado)) (first resultado))]
      (when-not (some? valor)
        (erro-sintaxe "numero esperado apos limitar"))
      [:estagio [:limitar valor] (nnext tokens)])

    (palavra? (first tokens) "selecionar")
    (let [[nomes restantes] (campos (next tokens))]
      [:projecao [:selecionar nomes] restantes])

    (palavra? (first tokens) "contar")
    [:terminal [:contar] (next tokens)]

    (palavra? (first tokens) "soma")
    (let [[nome restantes] (campo (next tokens) "apos soma")]
      [:terminal [:soma nome] restantes])

    (palavra? (first tokens) "media")
    (let [[nome restantes] (campo (next tokens) "apos media")]
      [:terminal [:media nome] restantes])

    (palavra? (first tokens) "agrupar")
    (let [depois-por (exigir-palavra (next tokens) "por" "apos agrupar")
          [nome depois-campo] (campo depois-por "apos agrupar por")
          depois-com (exigir-palavra depois-campo "com" "apos o campo de agrupamento")
          [agregacao restantes] (agregacao depois-com)]
      [:terminal [:agrupar-por nome agregacao] restantes])

    :else
    (erro-sintaxe (str "estagio desconhecido: " (second (first tokens))))))

(defn- pipeline [tokens estagios]
  (when (= :barra (first (first tokens)))
    (erro-sintaxe "estagio vazio apos barra vertical"))
  (let [[tipo no restantes] (elemento tokens)]
    (when-not (= :barra (first (first restantes)))
      (when-let [extra (first restantes)]
        (when-not (= :fecha-paren (first extra))
          (erro-sintaxe "tokens excedentes apos elemento"))))
    (case tipo
      :estagio
      (if (empty? restantes)
        {:estagios (conj estagios no) :terminal nil}
        (if (= :barra (first (first restantes)))
          (let [depois-barra (next restantes)]
            (when-not (seq depois-barra)
              (erro-sintaxe "estagio vazio apos barra vertical"))
            (pipeline depois-barra (conj estagios no)))
          (erro-sintaxe "tokens excedentes apos estagio")))

      :projecao
      (if (empty? restantes)
        {:estagios (conj estagios no) :terminal nil}
        (erro-sintaxe "selecionar deve ser o ultimo elemento"))

      :terminal
      (if (empty? restantes)
        {:estagios estagios :terminal no}
        (erro-sintaxe "elemento final deve ser o ultimo")))))

(defn analisar
  "Analisa uma consulta sem o comando QUERY e devolve uma AST de dados puros."
  [texto]
  (let [texto (str/trim (or texto ""))
        tokens (tokenizar texto)]
    (if (empty? tokens)
      {:estagios [] :terminal nil}
      (pipeline tokens []))))
