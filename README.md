# Integrantes

- Emanuelly Gomes
- Gabriel Frasão

# Query builder funcional em Clojure

## Execução

Requer Clojure CLI 1.12 ou compatível. Inicie a sessão passando o caminho do
CSV (delimitado por `;`) como argumento:

```sh
clojure -M:run dados/filmes.csv
```

Digite `QUERY` seguido de uma consulta por linha. `QUERY` sem consulta imprime
os registros; `EXIT` ou o fim da entrada encerra a sessão. Uma linha inválida
mostra `ERRO:` e não encerra uma sessão já iniciada. Para executar a suíte
automatizada:

```sh
clojure -M:test
```

## AST pública

O namespace `consultas.core` representa a consulta com mapas e vetores puros.
Os estágios são executados da esquerda para a direita. Projeção é um estágio
final; terminais ficam separadamente em `:terminal`. Consultas válidas não
contêm funções nem dependem do esquema:

```clojure
{:estagios [[:onde [:e [:= :genero "drama"] [:>= :nota 8]]]
            [:ordenar-por :nota :desc]
            [:selecionar [:titulo :nota]]]
 :terminal nil}
```

Os nós de estágio são:

```clojure
[:onde expressao]
[:ordenar-por campo :asc] ; ou :desc
[:limitar inteiro-nao-negativo]
[:selecionar [campo ...]] ; último estágio
```

As expressões são vetores recursivos: comparações `[:= campo literal]`,
`[:!= campo literal]`, `[:< campo literal]`, `[:<= campo literal]`,
`[:> campo literal]` e `[:>= campo literal]`; conjunção `[:e esquerda direita]`,
disjunção `[:ou esquerda direita]` e negação `[:nao expressao]`.

Terminais possíveis:

```clojure
[:contar]
[:soma campo]
[:media campo]
[:agrupar-por campo-agrupar agregacao]
```

`agregacao` tem a mesma estrutura dos três terminais escalares. Uma consulta
vazia é `{:estagios [] :terminal nil}`. O builder, ao tentar continuar uma
consulta já finalizada, devolve uma nova AST com `:erros`, por exemplo:

```clojure
{:estagios [[:selecionar [:titulo]]]
 :terminal nil
 :erros ["nao e permitido acrescentar um elemento apos o final da consulta"]}
```

Uma AST manual com nó de estágio desconhecido pode ser montada, por exemplo,
como `{:estagios [[:voar 3]] :terminal nil}`; a execução falha nomeando
`:voar`. Consultas válidas com parser e builder são dados comparáveis por `=`.

## Namespaces

- `consultas.main`: argumentos, leitura do arquivo, prompt, laço recursivo e
  apresentação de resultados; concentra os efeitos de I/O.
- `consultas.sintaxe`: tokenização e análise recursiva do texto para AST.
- `consultas.compilador`: validação contra esquema, compilação antecipada em
  funções compostas e agregações com `reduce`.
- `consultas.core`: leitura lógica e validação do CSV em dados, API pública do
  builder, análise e execução de consultas.

`consultas.core/csv->dados` aceita conteúdo textual CSV e devolve
`{:esquema [[campo tipo] ...] :registros [...]}`. As funções públicas exigidas
são `consulta`, `onde`, `selecionar`, `ordenar-por`, `limitar`, `analisar` e
`executar`.
