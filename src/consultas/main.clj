(ns consultas.main
  (:require [clojure.string :as str]
            [consultas.core :as core]))

(defn- tipo-agregacao [agregacao esquema]
  (let [[tipo campo] agregacao]
    (case tipo
      :contar :inteiro
      :soma (get (into {} esquema) campo)
      :media :decimal)))

(defn- formatar-decimal [valor]
  (.toPlainString
   (.setScale (bigdec valor) 2 java.math.RoundingMode/HALF_UP)))

(defn- formatar-valor [valor tipo]
  (if (= :decimal tipo)
    (formatar-decimal valor)
    (str valor)))

(defn- formatar-registro [registro campos esquema]
  (let [tipos (into {} esquema)]
    (str/join "; "
              (map (fn [campo]
                     (formatar-valor (get registro campo) (get tipos campo)))
                   campos))))

(defn- campos-saida [consulta esquema]
  (or (some (fn [[tipo campos]]
              (when (= :selecionar tipo) campos))
            (:estagios consulta))
      (mapv first esquema)))

(defn- imprimir-registros [registros consulta esquema]
  (let [registros (seq registros)]
    (if-not registros
      (println "(vazio)")
      (let [campos (campos-saida consulta esquema)]
        (doseq [registro registros]
          (println (formatar-registro registro campos esquema)))))))

(defn- imprimir-agrupamentos [grupos campo agregacao esquema]
  (if (empty? grupos)
    (println "(vazio)")
    (let [tipo-chave (get (into {} esquema) campo)
          tipo-valor (tipo-agregacao agregacao esquema)]
      (doseq [[chave valor] grupos]
        (println (str (formatar-valor chave tipo-chave)
                      "; "
                      (formatar-valor valor tipo-valor)))))))

(defn- imprimir-resultado [resultado consulta dados]
  (let [terminal (:terminal consulta)
        esquema (:esquema dados)]
    (if-not terminal
      (imprimir-registros resultado consulta esquema)
      (let [[tipo] terminal]
        (case tipo
          :agrupar-por
          (let [[_ campo agregacao] terminal]
            (imprimir-agrupamentos resultado campo agregacao esquema))

          :contar
          (println (formatar-valor resultado :inteiro))

          :soma
          (let [[_ campo] terminal]
            (println (formatar-valor resultado (get (into {} esquema) campo))))

          :media
          (println (formatar-valor resultado :decimal)))))))

(defn- executar-comando [linha dados]
  (cond
    (str/blank? linha)
    (throw (ex-info "linha em branco" {:tipo :comando}))

    (= "EXIT" linha)
    :sair

    :else
    (if-let [[_ texto] (re-matches #"(?s)[ \t]*QUERY(?:[ \t]+(.*))?[ \t]*" linha)]
      (let [consulta (core/analisar (or texto ""))
            resultado (core/executar consulta dados)]
        (if (and (map? resultado) (contains? resultado :erros))
          (throw (ex-info (str/replace (str/join "; " (:erros resultado))
                                       #":([\p{L}\p{N}_-]+)" "$1")
                          {:tipo :validacao}))
          (imprimir-resultado resultado consulta dados)))
      (throw (ex-info "comando desconhecido" {:tipo :comando})))))

(defn- sessao! [dados]
  (loop []
    (print "> ")
    (flush)
    (when-let [linha (read-line)]
      (let [resultado (try
                        (executar-comando linha dados)
                        (catch Exception erro
                          (println (str "ERRO: " (.getMessage erro)))
                          :continuar))]
        (when-not (= :sair resultado)
          (recur))))))

(defn- ler-csv [caminho]
  (try
    (core/csv->dados (slurp caminho))
    (catch clojure.lang.ExceptionInfo erro
      {:erros [(.getMessage erro)]})
    (catch java.io.IOException erro
      {:erros [(.getMessage erro)]})
    (catch NumberFormatException erro
      {:erros [(.getMessage erro)]})))

(defn- falha-inicializacao! [mensagem]
  (binding [*out* *err*]
    (println (str "ERRO: " mensagem)))
  (System/exit 1))

(defn- inicializar-sessao! [argumentos]
  (when-not (= 1 (count argumentos))
    (falha-inicializacao!
     (if (empty? argumentos)
       "informe o caminho do CSV"
       "informe somente um caminho de CSV")))
  (let [dados (ler-csv (first argumentos))]
    (if (contains? dados :erros)
      (falha-inicializacao! (first (:erros dados)))
      (sessao! dados))))

(defn -main [& argumentos]
  (inicializar-sessao! argumentos))
