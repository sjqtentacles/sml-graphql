(* graphql.sig

   A parser, AST and deterministic pretty-printer for GraphQL *executable*
   documents (queries, mutations, subscriptions and fragments), in pure
   Standard ML. Built on the vendored sml-parsec combinators; sml-json is
   vendored too so GraphQL list/object values bridge to `Json.json`.

   The grammar follows the GraphQL specification's ExecutableDocument: a
   document is a non-empty list of operation/fragment definitions. Whitespace,
   commas, `#` line comments and the Unicode BOM are insignificant (ignored).
   Strings are UTF-8, so a \uXXXX escape becomes UTF-8 bytes. Field/argument
   ordering is preserved exactly as written (source order), so the printer
   round-trips: `parse o printDocument o parse` is structurally equal to
   `parse` (compare with `documentEq`, which is real-aware).

   No FFI, threads, clock or randomness: the same input always parses to the
   same AST and prints to the same bytes under MLton and Poly/ML. *)

signature GRAPHQL =
sig
  (* ---- values --------------------------------------------------------
     GraphQL input values. Unlike JSON these include enum constants and
     variable references, so they get their own type. *)
  datatype value =
      VVar    of string                  (* $name (without the '$')        *)
    | VInt    of IntInf.int              (* arbitrary precision (any size) *)
    | VFloat  of real
    | VString of string
    | VBool   of bool
    | VNull
    | VEnum   of string                  (* an unquoted name, e.g. EMPIRE  *)
    | VList   of value list
    | VObject of (string * value) list    (* keys in source order          *)

  (* ---- type references (used by variable definitions) ---- *)
  datatype ty =
      TNamed   of string
    | TList    of ty
    | TNonNull of ty                       (* Named! or [Type]!             *)

  (* An argument or object field: a name paired with a value. *)
  type argument = string * value

  (* A directive: @name(args). *)
  type directive = { name : string, arguments : argument list }

  (* ---- selections ---- *)
  datatype selection =
      Field of
        { alias        : string option
        , name         : string
        , arguments    : argument list
        , directives   : directive list
        , selectionSet : selection list }   (* [] when there is no sub-set *)
    | FragmentSpread of
        { name : string, directives : directive list }
    | InlineFragment of
        { typeCondition : string option     (* `... on Type` -> SOME Type   *)
        , directives    : directive list
        , selectionSet  : selection list }

  type variableDefinition =
    { variable : string                     (* without the leading '$'      *)
    , ty : ty
    , defaultValue : value option }

  datatype operationType = Query | Mutation | Subscription

  datatype definition =
      OperationDefinition of
        { operation           : operationType
        , name                : string option
        , variableDefinitions : variableDefinition list
        , directives          : directive list
        , selectionSet        : selection list }
    | FragmentDefinition of
        { name          : string
        , typeCondition : string
        , directives    : directive list
        , selectionSet  : selection list }

  type document = definition list

  (* Raised by `parse` on a syntax error (message includes position). *)
  exception GraphQLError of string

  (* Parse a whole document. Raises `GraphQLError` on failure. *)
  val parse    : string -> document
  (* Non-raising variant: NONE on a syntax error. *)
  val parseOpt : string -> document option

  (* Deterministic, canonically-indented pretty-printer. The output re-parses
     to a `documentEq`-equal document (round-trip guarantee), and each float to
     exactly the same real.
     Raises `GraphQLError` on an infinite or NaN `VFloat`, which GraphQL has no
     literal for; `parse` never produces one. *)
  val printDocument : document -> string

  (* Real-aware structural equality (reals compared with an epsilon, 1E-9
     relative to 1 + |a| + |b|; NaN equals NaN), so parse/print round-trips can
     be checked without relying on polymorphic equality over `real` (which SML
     forbids). For an exact comparison compare the `printDocument` outputs. *)
  val valueEq    : value * value -> bool
  val documentEq : document * document -> bool

  (* ---- JSON bridge (to/from the vendored sml-json AST) ----------------
     valueToJson maps enums to JSON strings and a variable $v to the string
     "$v"; jsonToValue is the obvious inverse for the JSON-representable
     subset (strings come back as VString). *)
  val valueToJson : value -> Json.json
  val jsonToValue : Json.json -> value
end
