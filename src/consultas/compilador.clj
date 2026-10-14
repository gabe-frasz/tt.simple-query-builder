(ns consultas.compilador)

(def ^:private operadores #{:= :!= :< :<= :> :>=})
(def ^:private tipos-numericos #{:inteiro :decimal})
(def ^:private tipos-estagio #{:onde :ordenar-por :limitar :selecionar})
(def ^:private tipos-terminal #{:contar :soma :media :agrupar-por})
(def ^:private tipos-agregacao #{:contar :soma :media})

(defn- esquema->mapa [esquema]
  (into {} esquema))

(defn- tipo-campo [esquema campo]
  (get esquema campo ::inexistente))

(defn- nome-campo [campo]
  (if (keyword? campo) (name campo) (str campo)))

(defn- erro-campo [esquema campo]
  (when (= ::inexistente (tipo-campo esquema campo))
    [(str "campo inexistente: " (nome-campo campo))]))

(defn- tipo-literal [literal]
  (cond
    (string? literal) :texto
    (instance? java.math.BigDecimal literal) :decimal
    (integer? literal) :inteiro
    (number? literal) :decimal
    :else :incompativel))

(defn- comparar [esquerda direita]
  (if (and (number? esquerda) (number? direita))
    (compare (bigdec esquerda) (bigdec direita))
    (compare esquerda direita)))

(defn- erros-comparacao [esquema operador campo literal]
  (let [tipo (tipo-campo esquema campo)
        literal-tipo (tipo-literal literal)
        compativel? (or (and (contains? tipos-numericos tipo)
                             (contains? tipos-numericos literal-tipo))
                        (= tipo literal-tipo))]
    (concat
     (when-not (contains? operadores operador)
       [(str "operador de comparacao desconhecido: " operador)])
     (erro-campo esquema campo)
     (when (and (not= ::inexistente tipo) (not compativel?))
       [(str "comparacao entre " (name tipo) " e " (name literal-tipo)
             " no campo " (nome-campo campo))]))))

(defn- erros-numericos [esquema campo]
  (let [tipo (tipo-campo esquema campo)]
    (concat
     (erro-campo esquema campo)
     (when (and (not= ::inexistente tipo)
                (not (contains? tipos-numericos tipo)))
       [(str "agregacao numerica exige numero no campo " (nome-campo campo))]))))

(declare erros-expressao)

(defn- erros-expressao [expressao]
  (let [[tipo & argumentos] expressao
        n (count argumentos)]
    (case tipo
      :e (if (and (= n 2) (every? vector? argumentos))
           (mapcat erros-expressao argumentos)
           ["forma invalida para e"])
      :ou (if (and (= n 2) (every? vector? argumentos))
            (mapcat erros-expressao argumentos)
            ["forma invalida para ou"])
      :nao (if (and (= n 1) (vector? (first argumentos)))
             (erros-expressao (first argumentos))
             ["forma invalida para nao"])
      (:= :!= :< :<= :> :>=)
      (if (and (= n 2)
               (keyword? (first argumentos))
               (or (string? (second argumentos)) (number? (second argumentos))))
        []
        [(str "forma invalida para comparacao " tipo)])
       nil)))

(defn- predicado-comparacao [operador campo literal registro]
  (operador (get registro campo) literal))

(defn- compilador-comparacao [operador]
  (case operador
    := (fn [a b] (zero? (comparar a b)))
    :!= (fn [a b] (not (zero? (comparar a b))))
    :< (fn [a b] (neg? (comparar a b)))
    :<= (fn [a b] (not (pos? (comparar a b))))
    :> (fn [a b] (pos? (comparar a b)))
    :>= (fn [a b] (not (neg? (comparar a b))))))

(defn- compilar-expressao [expressao esquema]
  (let [[tipo & argumentos] expressao]
    (case tipo
      :e
      (let [[a b] argumentos
            esquerda (compilar-expressao a esquema)
            direita (compilar-expressao b esquema)
            erros (vec (concat (:erros esquerda) (:erros direita)))]
        (if (seq erros)
          {:erros erros}
          {:funcao (fn [registro]
                     (and ((:funcao esquerda) registro)
                          ((:funcao direita) registro)))
           :erros []}))

      :ou
      (let [[a b] argumentos
            esquerda (compilar-expressao a esquema)
            direita (compilar-expressao b esquema)
            erros (vec (concat (:erros esquerda) (:erros direita)))]
        (if (seq erros)
          {:erros erros}
          {:funcao (fn [registro]
                     (or ((:funcao esquerda) registro)
                         ((:funcao direita) registro)))
           :erros []}))

      :nao
      (let [compilada (compilar-expressao (first argumentos) esquema)]
        (if (seq (:erros compilada))
          {:erros (vec (:erros compilada))}
          {:funcao (complement (:funcao compilada)) :erros []}))

      (:= :!= :< :<= :> :>=)
      (let [[campo literal] argumentos
            erros (erros-comparacao esquema tipo campo literal)]
        (if (seq erros)
          {:erros (vec erros)}
          {:funcao (partial predicado-comparacao
                            (compilador-comparacao tipo)
                            campo
                            (if (number? literal) (bigdec literal) literal))
           :erros []})))))

(defn- projetar [campos registros]
  (map #(select-keys % campos) registros))

(defn- ordenar [campo comparador registros]
  (sort-by #(get % campo) comparador registros))

(defn- erros-estagio [estagio]
  (let [[tipo & argumentos] estagio
        n (count argumentos)]
    (case tipo
      :onde (if (and (= n 1) (vector? (first argumentos)))
              (erros-expressao (first argumentos))
              ["forma invalida para onde"])
      :ordenar-por (when-not (and (= n 2) (keyword? (first argumentos)))
                     ["forma invalida para ordenar-por"])
      :limitar (when-not (= n 1) ["forma invalida para limitar"])
      :selecionar (when-not (and (= n 1)
                                 (vector? (first argumentos))
                                 (seq (first argumentos))
                                 (every? keyword? (first argumentos)))
                    ["forma invalida para selecionar"])
      nil)))

(defn- compilar-estagio [estagio esquema]
  (let [[tipo & argumentos] estagio]
    (case tipo
      :onde
      (let [compilada (compilar-expressao (first argumentos) esquema)]
        (if (seq (:erros compilada))
          {:erros (:erros compilada)}
          {:funcao (partial filter (:funcao compilada)) :erros []}))

      :ordenar-por
      (let [[campo ordem] argumentos
            erros (erro-campo esquema campo)
            comparador (case ordem
                         :asc comparar
                         :desc (fn [a b] (comparar b a))
                         nil)]
        (cond
          (seq erros) {:erros (vec erros)}
          comparador {:funcao (partial ordenar campo comparador) :erros []}
          :else {:erros [(str "ordem desconhecida: " ordem)]}))

      :limitar
      (let [quantidade (first argumentos)]
        (if (and (integer? quantidade) (not (neg? quantidade)))
          {:funcao (partial take quantidade) :erros []}
          {:erros ["limite deve ser um inteiro nao negativo"]}))

      :selecionar
      (let [campos (first argumentos)
            erros (vec (mapcat #(erro-campo esquema %) campos))]
        (if (seq erros)
          {:erros erros}
          {:funcao (partial projetar campos) :erros []})))))

(defn- reduzir-contagem [registros]
  (reduce (fn [total _] (inc total)) 0 registros))

(defn- reduzir-soma [campo zero registros]
  (reduce (fn [total registro]
            (+ total (get registro campo)))
          zero
          registros))

(defn- reduzir-media [campo zero registros]
  (let [[soma quantidade]
        (reduce (fn [[total n] registro]
                  [(+ total (get registro campo)) (inc n)])
                [zero 0]
                registros)]
    (if (zero? quantidade)
      0.00M
      (.divide (bigdec soma) (bigdec quantidade)
               java.math.MathContext/DECIMAL128))))

(defn- zero-campo [esquema campo]
  (if (= :decimal (tipo-campo esquema campo)) 0M 0))

(defn- erros-agregacao [agregacao]
  (let [[tipo & argumentos] agregacao
        n (count argumentos)]
    (case tipo
      :contar (when-not (zero? n) ["contar nao recebe campos"])
      (:soma :media) (when-not (and (= n 1) (keyword? (first argumentos)))
                       [(str "forma invalida para " tipo)])
      [(str "agregacao desconhecida: " tipo)])))

(defn- compilar-agregacao [agregacao esquema]
  (let [[tipo campo] agregacao]
    (case tipo
      :contar {:funcao reduzir-contagem :erros []}
      :soma (let [erros (erros-numericos esquema campo)]
              (if (seq erros)
                {:erros (vec erros)}
                {:funcao (partial reduzir-soma campo (zero-campo esquema campo))
                 :erros []}))
      :media (let [erros (erros-numericos esquema campo)]
               (if (seq erros)
                 {:erros (vec erros)}
                 {:funcao (partial reduzir-media campo (zero-campo esquema campo))
                  :erros []})))))

(declare compilar-agrupamento)

(defn- compilar-terminal [terminal esquema]
  (let [[tipo campo & argumentos] terminal]
    (case tipo
      :contar (compilar-agregacao terminal esquema)
      :soma (compilar-agregacao terminal esquema)
      :media (compilar-agregacao terminal esquema)
      :agrupar-por
      (let [agregacao (first argumentos)
            forma-erros (when-not (and (= 1 (count argumentos))
                                       (keyword? campo))
                          ["forma invalida para agrupar-por"])]
        (when-not (contains? tipos-agregacao (first agregacao))
          (throw (IllegalArgumentException.
                  (str "No matching clause: " (first agregacao)))))
        (case (first agregacao)
          :contar (compilar-agrupamento campo agregacao esquema forma-erros)
          :soma (compilar-agrupamento campo agregacao esquema forma-erros)
          :media (compilar-agrupamento campo agregacao esquema forma-erros))))))

(defn- compilar-agrupamento [campo agregacao esquema forma-erros]
  (let [agregado (compilar-agregacao agregacao esquema)
        erros (vec (concat forma-erros (erro-campo esquema campo) (:erros agregado)))]
    (if (seq erros)
      {:erros erros}
      {:funcao (fn [registros]
                 (->> (group-by #(get % campo) registros)
                      (map (fn [[chave grupo]]
                             [chave ((:funcao agregado) grupo)]))
                      (sort-by first comparar)
                      vec))
       :erros []})))

(defn- validar-finalizacao [estagios]
  (let [indice-final (first
                      (keep-indexed
                       (fn [indice estagio]
                         (let [tipo (first estagio)
                               finaliza? (or (= :selecionar tipo)
                                              (and (< indice (dec (count estagios)))
                                           (contains? #{:contar :soma :media :agrupar-por}
                                                      tipo)))]
                           (when finaliza? indice)))
                       estagios))]
    (when (and (some? indice-final)
               (< indice-final (dec (count estagios))))
      [(if (= :selecionar (first (nth estagios indice-final)))
         "elemento apos a projecao da consulta"
         "elemento apos a finalizacao da consulta")])) )

(defn- validar-formas [consulta]
  (let [estagios (:estagios consulta)
        terminal (:terminal consulta)
        erros-estagios (mapcat (fn [estagio]
                                 (if-not (vector? estagio)
                                   [(str "estagio invalido: " estagio)]
                                   (case (first estagio)
                                     :onde (erros-estagio estagio)
                                     :ordenar-por (erros-estagio estagio)
                                     :limitar (erros-estagio estagio)
                                     :selecionar (erros-estagio estagio)
                                     nil)))
                               estagios)
        erros-terminal (when (some? terminal)
                         (if-not (vector? terminal)
                           ["terminal deve ser vetor"]
                           (let [[tipo campo agregacao] terminal]
                             (case tipo
                               :contar (erros-agregacao terminal)
                               :soma (erros-agregacao terminal)
                               :media (erros-agregacao terminal)
                               :agrupar-por
                               (concat (when-not (and (= 3 (count terminal))
                                                      (keyword? campo)
                                                      (vector? agregacao))
                                         ["forma invalida para agrupar-por"])
                                         (when (vector? agregacao)
                                           (erros-agregacao agregacao)))
                                nil))))]
    (vec (concat (:erros consulta)
                 erros-estagios
                 (mapcat (fn [estagio]
                           (when (and (vector? estagio) (= :onde (first estagio)))
                             (erros-expressao (second estagio))))
                         estagios)
                 (validar-finalizacao estagios)
                 (when (and (some? terminal)
                            (some #(and (vector? %) (= :selecionar (first %))) estagios))
                   ["consulta nao pode ter projecao e terminal ao mesmo tempo"])
                 erros-terminal))))

(defn compilar-consulta
  "Valida e compila a consulta antes de aplicar funcoes aos registros."
  [consulta dados]
  (if-not (and (map? consulta)
               (= #{:estagios :terminal} (set (keys consulta)))
               (vector? (:estagios consulta))
               (or (nil? (:terminal consulta)) (vector? (:terminal consulta))))
    {:erros ["consulta invalida: esperava :estagios e :terminal"]}
    (let [esquema (esquema->mapa (:esquema dados))
          erros (validar-formas consulta)
          compilados (mapv #(compilar-estagio % esquema) (:estagios consulta))
          compilado-terminal (when (some? (:terminal consulta))
                               (compilar-terminal (:terminal consulta) esquema))
          erros (vec (concat erros
                             (mapcat :erros compilados)
                             (:erros compilado-terminal)))]
      (if (seq erros)
        (if (and (vector? (:terminal consulta))
                 (= :agrupar-por (first (:terminal consulta)))
                 (vector? (nth (:terminal consulta) 2 nil))
                 (not (contains? tipos-agregacao
                                 (first (nth (:terminal consulta) 2 nil)))))
          (throw (IllegalArgumentException.
                  (str "No matching clause: "
                       (first (nth (:terminal consulta) 2)))))
          {:erros erros})
        {:pipeline (reduce (fn [antes depois] (comp depois antes))
                           identity
                           (map :funcao compilados))
         :terminal-fn (:funcao compilado-terminal)
         :tem-terminal? (some? (:terminal consulta))}))))
