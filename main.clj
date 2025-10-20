(ns query-builder.teste2
  (:require [clojure.string :as str]))

;; Operadores
(defn processar-operador [campo operador valor]
  (case operador
    :igual_a (str campo " = " (if (string? valor) (str "\"" valor "\"") valor))
    :diferente_de (str campo " != " (if (string? valor) (str "\"" valor "\"") valor))
    :maior_que (str campo " > " valor)
    :menor_que (str campo " < " valor)
    :maior_ou_igual (str campo " >= " valor)
    :menor_ou_igual (str campo " <= " valor)
    :em (str campo " IN " (pr-str valor))
    :nao_em (str campo " NOT IN " (pr-str valor))
    :like (str campo " LIKE " (if (string? valor) (str "\"" valor "\"") valor))
    :valor (str campo " = " (if (string? valor) (str "'" valor "'") valor))))

;; Extração
(defn extrair-dados [x]
  (let [campo (str/replace (name (:campo x)) "'" "")
        operadores (dissoc x :campo)
        [operador valor] (first operadores)]
    (processar-operador campo operador valor)))

;; Combinadores
(defn traduz-condicao [condicao]
  (cond
    (string? condicao) condicao
    (map? condicao) (extrair-dados condicao)
    :else ""))

(defn e-s [lista]
  (let [processadas (map traduz-condicao lista)
        so-validas (filter #(not (str/blank? %)) processadas)]
    (if (seq so-validas)
      (str "(" (str/join " AND " so-validas) ")")"")))

(defn ou-s [lista]
  (let [processadas (map traduz-condicao lista)
        so-validas (filter #(not (str/blank? %)) processadas)]
    (if (seq so-validas)
      (str "(" (str/join " OR " so-validas) ")")"")))

(defn ors [condicoes] (ou-s condicoes))

;; SQL Query
(defn construtor-queries ([tabela lista]
   (str "SELECT * FROM " tabela " WHERE " (e-s lista)))
  ([tabela campos filtro-resolvido]
   (let [where-clause (if (string? filtro-resolvido)
                        filtro-resolvido
                        (e-s filtro-resolvido))
         campos-str (clojure.string/join ", " campos)]
     (str "SELECT " campos-str " FROM " tabela " WHERE " where-clause))))

;; Alta Ordem
(defn busca_tabela [tabela]
  (partial construtor-queries tabela))

(defn campos [lista-campos]
  (fn [query-builder]
    (fn [filtros]
      (query-builder lista-campos filtros))))

(defn filtros [condicoes]
  (fn [query-builder]
    (query-builder condicoes)))

;; Entrada
(def filtros-data
  (e-s [{:campo 'nome', :igual_a "Jose"},
        {:campo 'idade', :maior_que 20},
        {:campo 'id', :em [10 20 30]},
        {:campo 'status', :igual_a true},
        (ors [{:campo 'camiseta', :valor "verde"}, {:campo 'camiseta', :valor "azul"}])]))

(def tabela-fn (busca_tabela "usuario"))
(def campos-hof ((campos ["abc" "xyz"]) tabela-fn))
(def query-final ((filtros filtros-data) campos-hof))

(println query-final)