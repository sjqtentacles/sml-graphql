# sml-graphql

[![CI](https://github.com/sjqtentacles/sml-graphql/actions/workflows/ci.yml/badge.svg)](https://github.com/sjqtentacles/sml-graphql/actions/workflows/ci.yml)

A parser, AST and deterministic pretty-printer for **GraphQL executable
documents** (queries, mutations, subscriptions and fragments) in pure Standard
ML. Built on the [sml-parsec](https://github.com/sjqtentacles/sml-parsec)
combinators, with [sml-json](https://github.com/sjqtentacles/sml-json) vendored
so GraphQL list/object values bridge cleanly to `Json.json`.

No FFI, threads, clock or randomness: the same source always parses to the same
AST and prints to the same bytes under **MLton** and **Poly/ML**. Whitespace,
commas, `#` comments and the Unicode BOM are insignificant; field/argument ordering is preserved
exactly as written, so `parse` ∘ `printDocument` ∘ `parse` round-trips
(structurally, via the real-aware `documentEq`), and every float reads back exactly.

- Full executable-document grammar: operations (`query` / `mutation` /
  `subscription`, named or shorthand), variable definitions with default values
  and `[T!]!` types, fields with aliases/arguments/directives/sub-selections,
  fragment definitions, fragment spreads (`...F`) and inline fragments
  (`... on T`).
- GraphQL values: ints, floats, strings, booleans, `null`, enums, lists,
  objects and `$variables` — distinct from JSON, so they get their own `value`
  type.
- `valueToJson` / `jsonToValue` bridge to the vendored `Json.json` AST (enums
  serialize as JSON strings).

## API

```sml
structure Graphql : sig
  datatype value =
      VVar of string | VInt of IntInf.int | VFloat of real | VString of string
    | VBool of bool | VNull | VEnum of string
    | VList of value list | VObject of (string * value) list
  datatype ty = TNamed of string | TList of ty | TNonNull of ty
  type argument  = string * value
  type directive = { name : string, arguments : argument list }
  datatype selection =
      Field of { alias : string option, name : string, arguments : argument list,
                 directives : directive list, selectionSet : selection list }
    | FragmentSpread of { name : string, directives : directive list }
    | InlineFragment of { typeCondition : string option,
                          directives : directive list, selectionSet : selection list }
  type variableDefinition = { variable : string, ty : ty, defaultValue : value option }
  datatype operationType = Query | Mutation | Subscription
  datatype definition =
      OperationDefinition of { operation : operationType, name : string option,
                               variableDefinitions : variableDefinition list,
                               directives : directive list, selectionSet : selection list }
    | FragmentDefinition of { name : string, typeCondition : string,
                              directives : directive list, selectionSet : selection list }
  type document = definition list

  exception GraphQLError of string
  val parse         : string -> document       (* raises GraphQLError *)
  val parseOpt      : string -> document option
  val printDocument : document -> string       (* raises GraphQLError on inf/nan *)
  val valueEq       : value * value -> bool
  val documentEq    : document * document -> bool
  val valueToJson   : value -> Json.json
  val jsonToValue   : Json.json -> value
end
```

## Example

```sml
val doc = Graphql.parse "{ hero { name friends { name } } }"
val () = print (Graphql.printDocument doc)
(* {
     hero {
       name
       friends {
         name
       }
     }
   } *)

(* enums bridge to JSON strings *)
val j = Graphql.valueToJson
          (Graphql.VObject [("episode", Graphql.VEnum "EMPIRE")])
val "{\"episode\":\"EMPIRE\"}" = JsonPretty.toString j
```

Running [`examples/demo.sml`](examples/demo.sml) with `make example` prints:

```
Parsed a GraphQL document with 2 definitions.

Canonical pretty-print:
query HeroComparison($first: Int = 3) {
  leftComparison: hero(episode: EMPIRE) {
    ...comparisonFields
  }
  rightComparison: hero(episode: JEDI) {
    ...comparisonFields
  }
}

fragment comparisonFields on Character {
  name
  friendsConnection(first: $first) {
    totalCount
    edges {
      node {
        name
      }
    }
  }
}

Round-trip structurally equal: true

GraphQL value as JSON:
{"episode":"EMPIRE","ids":[1000,1002],"includeName":true,"nickname":null}
```

## Build & test

Requires [MLton](http://mlton.org/) and/or [Poly/ML](https://polyml.org/).

```sh
make test        # build + run the suite under MLton
make test-poly   # run the suite under Poly/ML
make all-tests   # both
make example     # build + run the demo
make clean
```

## Installing with smlpkg

```sh
smlpkg add github.com/sjqtentacles/sml-graphql
smlpkg sync
```

Reference `src/graphql.mlb` from your own `.mlb` (MLton / MLKit); it pulls in
the vendored `sml-json` core (which bundles `sml-parsec`). For Poly/ML, load the
sources in the order used by the `test-poly` target in the
[`Makefile`](Makefile).

## Layout

```
sml.pkg                                       smlpkg manifest (requires sml-parsec, sml-json)
Makefile                                      MLton + Poly/ML targets
.github/workflows/ci.yml                      CI: MLton + Poly/ML
src/
  graphql.sig    GRAPHQL signature (AST + API)
  graphql.sml    parser, pretty-printer, JSON bridge
  graphql.mlb    public basis (brings in vendored sml-json)
lib/github.com/sjqtentacles/sml-json/         VENDORED sml-json
  src/...                                        JSON AST + parser + serializer
  lib/github.com/sjqtentacles/sml-parsec/        VENDORED sml-parsec (single copy)
examples/
  demo.sml       parse / print / round-trip / JSON-bridge walkthrough
test/
  harness.sml    shared assertion harness
  test.sml       Star Wars spec vectors + round-trips (90 checks)
  entry.sml / main.sml
tools/polybuild  Poly/ML build wrapper
```

## Tests

90 deterministic checks over the canonical GraphQL specification examples:
the shorthand hero query, a named query with variables and an `Episode!`
argument, a mutation, a subscription, fragment definitions with spreads,
inline fragments (`... on Droid` / `... on Human`), aliases, `@include`/`@skip`
directives, complex argument values (nested objects/lists/enums/`null`/floats),
variable default values and `[String!]!` types, comment/comma insignificance,
canonical pretty-print output, the JSON value bridge, and the lexical rules for
`\u` escapes, string characters, the BOM, numbers and exact floats. Every specification
example is also re-printed and re-parsed to assert a structural round-trip. Run
`make all-tests` to verify identical output under both compilers.

## License

MIT. See [LICENSE](LICENSE).
