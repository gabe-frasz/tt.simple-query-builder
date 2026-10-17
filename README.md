# Simple Query Builder

A small query engine over semicolon-delimited CSV files. `clojure -M:run <file.csv>`
loads the file, reads a typed schema from its header and opens an interactive
session where each line is a query. A query is a pipeline of stages (`where`,
`order by`, `limit`, `select`), optionally ending in an aggregation (`count`,
`sum`, `avg`, `group by ... with`).

There is no sample data in the repository; the example below is all you need.

## Requirements

- [Clojure CLI](https://clojure.org/guides/install_clojure), with `clojure` on your `PATH`.
- No other dependencies.

## Running

```sh
clojure -M:run <file.csv>
```

Exactly one CSV path argument is required. `-h` or `--help` prints the usage and
exits with status 0 without opening a session:

```sh
clojure -M:run --help
```

Invocation errors (missing or extra arguments) and initialization failures
(unreadable file or malformed CSV) exit with a non-zero status; see
[Exit codes](#exit-codes).

## CSV format

The first line is the header: `field:type` declarations separated by `;`. The
supported types are:

- `integer` — whole numbers, optionally signed.
- `decimal` — numbers with a decimal point; scientific notation such as `1.5e3` is accepted.
- `text` — everything else.

Every following line is a record with one value per header field, in header
order, also separated by `;`. Save this as `movies.csv` to follow the examples:

```
title:text;year:integer;genre:text;rating:decimal
Alpha;2002;drama;8.6
Bravo;1998;drama;8.0
Charlie;2000;comedy;8.6
Delta;2007;action;8.0
```

Rules:

- No quoting, escaping or empty fields: a `;` always separates two fields, so no
  value may contain one.
- Field names may contain letters, digits, `_` and `-`; they must be unique and
  are case-sensitive.
- Lines end with LF or CRLF; the final newline is optional. Blank lines are not
  allowed.
- Whitespace around header declarations and numeric values is trimmed; text
  values are preserved exactly, including leading and trailing spaces.
- A header-only file is valid and represents an empty dataset.

## Query language

A query is a pipeline of stages separated by `|`, executed from left to right;
every query starts from the original loaded records. Instead of a projection, a
query may end with a single aggregation (a *terminal*):

```
where <expr> | order by <field> [desc] | limit <n> | select <field>[, <field>...]
count | sum <field> | avg <field> | group by <field> with <aggregation>
```

### Stages

| Stage | Meaning |
|-------|---------|
| `where <expr>` | Keeps only the records matching the expression. |
| `order by <field>` | Stable ascending sort by the field. |
| `order by <field> desc` | Stable descending sort by the field. |
| `limit <n>` | Keeps the first `n` records; `n` must be a non-negative integer. `limit 0` yields an empty result. |
| `select <field>[, <field>...]` | Final projection: prints only these fields, in this order. Must be the last element of the query. |

Without `select`, all fields are printed in schema order.

### Expressions

- Comparisons: `<field> = <literal>`, `!=`, `<`, `<=`, `>`, `>=`.
- `and` and `or` combine two expressions, `not` negates one, and parentheses group.
- Precedence: `not` > `and` > `or`.
- Literals: text in double quotes (`"drama"`), integers (`8`) and decimals (`8.5`).
- Text literals have no escape syntax: a backslash is an ordinary character and
  a quote cannot appear inside a literal. Spaces, commas, `|` and parentheses
  inside quotes are plain content.
- Numbers compare numerically regardless of type, so `rating = 8` matches
  `8.0`. Text compares only with text; comparing text with a number, or using a
  non-numeric field in `sum`/`avg`, is a validation error.
- Keywords (`where`, `order`, `and`, ...) are lowercase and case-sensitive, and
  so are field names.

### Terminals

A terminal summarizes the pipeline result and cannot be combined with `select`:

| Terminal | Result |
|----------|--------|
| `count` | Number of records. |
| `sum <field>` | Sum of a numeric field. |
| `avg <field>` | Average of a numeric field. |
| `group by <field> with <aggregation>` | One `key; value` row per group, sorted ascending by key; `<aggregation>` is `count`, `sum <field>` or `avg <field>`. |

Aggregations over an empty result are zero (`0` or `0.00`).

## Session

Once the CSV loads, the session shows the `> ` prompt and reads one query per
line — no prefix needed:

```
$ clojure -M:run movies.csv
> where genre = "drama" and rating >= 8 | order by rating desc | limit 1
Alpha; 2002; drama; 8.60
> count
4
> \quit
```

Blank lines are ignored. `\quit` or the end of input (Ctrl-D) exits with status
0. Errors — syntax, validation or unknown meta-command — print a single
`ERROR:` line and the session continues; stack traces are never shown.

Meta-commands are recognized only when the line starts with `\`. A line with
leading whitespace is treated as a query and reports an `ERROR:` line:

| Meta-command | Effect |
|--------------|--------|
| `\help` | Shows the meta-commands, a syntax summary and two examples. |
| `\schema` | Prints one `field: type` line per field, in header order. |
| `\quit` | Ends the session. |

Anything else starting with `\` prints `ERROR: unknown meta-command: \foo`.

## Output formatting

- One line per record, no header; values are joined with `; `.
- Fields appear in `select` order, or in schema order without a projection.
- Integers print without decimal places; decimals always print with exactly two
  decimal places and a `.`, rounding half up (`8.6` prints as `8.60`, `8.005` as
  `8.01`); text prints as stored.
- Empty record results and empty groups print `(empty)`.
- Aggregations print a single value: `count` as an integer, `sum` formatted like
  its field, `avg` as a decimal.
- `group by` prints `key; value` per group, keys and aggregate formatted by type
  as above.

## Exit codes

| Code | When |
|------|------|
| `0` | `-h`/`--help`, or a session ended by `\quit` or the end of input. |
| `1` | Invocation error (no CSV path or more than one) or initialization failure (unreadable file or malformed CSV). |

Invocation and initialization errors print a single `ERROR:` line to standard
error, never open the session and expose no stack trace. Errors inside the
session print to standard output and keep the session running.

## Project structure

| Namespace | Responsibility |
|-----------|----------------|
| `query-builder.core` | Thin public facade: query builders, `parse` and `execute`. |
| `query-builder.csv` | CSV text to ordered schema and typed records (`csv->data`); no I/O. |
| `query-builder.parser` | Query text to AST (`parse`); throws `ex-info` on malformed text. |
| `query-builder.compiler` | AST to compiled functions, validated against the schema (`compile-query`); returns `{:errors [...]}` or the compiled pipeline. |
| `query-builder.cli` | Argument handling, file loading, session loop and output; the only namespace with I/O side effects. |

Run the test suite with:

```sh
clojure -M:test
```

## Using as a library

Queries are pure data. The AST has a vector of stages and a single terminal (or
`nil`):

```clojure
{:stages [[:where [:and [:= :genre "drama"] [:>= :score 8]]]
          [:order-by :score :desc]
          [:limit 1]
          [:select [:title :score]]]
 :terminal nil}
```

- Stage nodes: `[:where expr]`, `[:order-by field :asc|:desc]`, `[:limit n]`,
  `[:select [field ...]]`.
- Terminal nodes: `[:count]`, `[:sum field]`, `[:avg field]`,
  `[:group-by field aggregation]`, where `aggregation` is `[:count]`,
  `[:sum field]` or `[:avg field]`.
- Expressions: `[op field literal]` with `op` one of `= != < <= > >=`, plus
  `[:and e1 e2]`, `[:or e1 e2]` and `[:not e]`. Types are `:integer`,
  `:decimal` and `:text`.

Execution data is a map with an ordered schema and typed records:

```clojure
{:schema [[:title :text] [:year :integer] [:rating :decimal]]
 :records [{:title "Alpha" :year 2002 :rating 8.6M}
           {:title "Bravo" :year 1998 :rating 8.0M}]}
```

Public API:

| Function | Description |
|----------|-------------|
| `query-builder.core/query` | Creates an empty query: all records, original order. |
| `query-builder.core/where` | Appends a filter expression. |
| `query-builder.core/order-by` | Appends an ordering; the order is `:asc` or `:desc`. |
| `query-builder.core/limit` | Appends a non-negative integer limit. |
| `query-builder.core/select` | Appends the final field projection. |
| `query-builder.core/parse` | Parses query text into an AST, the same shape the builders produce. |
| `query-builder.core/execute` | Validates and executes a query against data; returns records, a scalar, group pairs, or `{:errors [...]}`. |
| `query-builder.csv/csv->data` | Converts CSV text into `{:schema ... :records ...}`. |
| `query-builder.compiler/compile-query` | Validates an AST against a schema and returns the compiled pipeline or `{:errors [...]}`; used by `execute`. |

Example:

```clojure
(require '[query-builder.core :as qb]
         '[query-builder.csv :as csv])

(def data (csv/csv->data (slurp "movies.csv")))

(def q (-> (qb/query)
           (qb/where [:and [:= :genre "drama"] [:>= :rating 8]])
           (qb/order-by :rating :desc)
           (qb/limit 1)
           (qb/select [:title :rating])))

(qb/execute q data)
;; => ({:title "Alpha", :rating 8.6M})
```

The builder is infallible and pure: every function returns a new query and
never throws. `execute` is the single validation point — an invalid query, such
as one derived after `select`, returns `{:errors [...]}` with at least one
reason instead of throwing. The one exception is a hand-built AST containing an
unknown node: `execute` then throws `ex-info` naming the node instead of
silently ignoring it.
