(* Tests for sml-graphql: canonical GraphQL executable documents (the Star Wars
   examples from the spec), AST structure checks, parse/print round-trips, and
   the JSON value bridge. Reference ASTs are written out by hand. *)

structure Tests =
struct
  open Harness
  structure G = Graphql

  (* round-trip: parse, print, re-parse, structurally compare. *)
  fun roundTrips s =
      let
        val d1 = G.parse s
        val d2 = G.parse (G.printDocument d1)
      in
        G.documentEq (d1, d2)
      end

  fun runAll () =
    let
      (* ---------- 1. anonymous shorthand query ---------- *)
      val () = section "shorthand query { hero { name friends { name } } }"
      val src1 = "{ hero { name friends { name } } }"
      val ast1 =
        [ G.OperationDefinition
            { operation = G.Query, name = NONE, variableDefinitions = [],
              directives = [],
              selectionSet =
                [ G.Field
                    { alias = NONE, name = "hero", arguments = [], directives = [],
                      selectionSet =
                        [ G.Field { alias = NONE, name = "name", arguments = [],
                                    directives = [], selectionSet = [] },
                          G.Field { alias = NONE, name = "friends", arguments = [],
                                    directives = [],
                                    selectionSet =
                                      [ G.Field { alias = NONE, name = "name",
                                                  arguments = [], directives = [],
                                                  selectionSet = [] } ] } ] } ] } ]
      val () = check "parses to expected AST" (G.documentEq (G.parse src1, ast1))
      val () = check "round-trips" (roundTrips src1)

      (* ---------- 2. named query with variables + argument ---------- *)
      val () = section "query Hero($ep: Episode!) { hero(episode: $ep) { name } }"
      val src2 = "query Hero($ep: Episode!) { hero(episode: $ep) { name } }"
      val ast2 =
        [ G.OperationDefinition
            { operation = G.Query, name = SOME "Hero",
              variableDefinitions =
                [ { variable = "ep", ty = G.TNonNull (G.TNamed "Episode"),
                    defaultValue = NONE } ],
              directives = [],
              selectionSet =
                [ G.Field
                    { alias = NONE, name = "hero",
                      arguments = [ ("episode", G.VVar "ep") ],
                      directives = [],
                      selectionSet =
                        [ G.Field { alias = NONE, name = "name", arguments = [],
                                    directives = [], selectionSet = [] } ] } ] } ]
      val () = check "parses to expected AST" (G.documentEq (G.parse src2, ast2))
      val () = check "round-trips" (roundTrips src2)

      (* ---------- 3. mutation ---------- *)
      val () = section "mutation"
      val src3 =
        "mutation { likeStory(storyID: 12345) { story { likeCount } } }"
      val ast3 =
        [ G.OperationDefinition
            { operation = G.Mutation, name = NONE, variableDefinitions = [],
              directives = [],
              selectionSet =
                [ G.Field
                    { alias = NONE, name = "likeStory",
                      arguments = [ ("storyID", G.VInt 12345) ],
                      directives = [],
                      selectionSet =
                        [ G.Field { alias = NONE, name = "story", arguments = [],
                                    directives = [],
                                    selectionSet =
                                      [ G.Field { alias = NONE, name = "likeCount",
                                                  arguments = [], directives = [],
                                                  selectionSet = [] } ] } ] } ] } ]
      val () = check "parses to expected AST" (G.documentEq (G.parse src3, ast3))
      val () = check "round-trips" (roundTrips src3)

      (* ---------- 4. subscription ---------- *)
      val () = section "subscription"
      val src4 = "subscription Sub { newMessage { body sender } }"
      val () =
        check "operationType is Subscription"
          (case G.parse src4 of
               [ G.OperationDefinition { operation = G.Subscription, ... } ] => true
             | _ => false)
      val () = check "round-trips" (roundTrips src4)

      (* ---------- 5. fragment definition + spread ---------- *)
      val () = section "fragment definition + spread"
      val src5 =
        "{ leftComparison: hero(episode: EMPIRE) { ...comparisonFields } } "
        ^ "fragment comparisonFields on Character { name appearsIn }"
      val d5 = G.parse src5
      val () = checkInt "two definitions" (2, List.length d5)
      val () =
        check "second def is a fragment on Character"
          (case d5 of
               [ _, G.FragmentDefinition { name = "comparisonFields",
                                           typeCondition = "Character", ... } ] => true
             | _ => false)
      val () =
        check "alias + spread present"
          (case d5 of
               (G.OperationDefinition { selectionSet =
                  [ G.Field { alias = SOME "leftComparison", name = "hero",
                              arguments = [("episode", G.VEnum "EMPIRE")],
                              selectionSet =
                                [ G.FragmentSpread { name = "comparisonFields", ... } ],
                              ... } ], ... }) :: _ => true
             | _ => false)
      val () = check "round-trips" (roundTrips src5)

      (* ---------- 6. inline fragment ---------- *)
      val () = section "inline fragment ... on Droid"
      val src6 =
        "query H($ep: Episode) { hero(episode: $ep) { name "
        ^ "... on Droid { primaryFunction } ... on Human { height } } }"
      val d6 = G.parse src6
      val () =
        check "inline fragments parsed"
          (case d6 of
               [ G.OperationDefinition { selectionSet =
                  [ G.Field { selectionSet =
                      [ G.Field { name = "name", ... },
                        G.InlineFragment { typeCondition = SOME "Droid", ... },
                        G.InlineFragment { typeCondition = SOME "Human", ... } ],
                      ... } ], ... } ] => true
             | _ => false)
      val () = check "round-trips" (roundTrips src6)

      (* ---------- 7. directives ---------- *)
      val () = section "directives @include / @skip"
      val src7 =
        "query Q($x: Boolean!, $y: Boolean!) "
        ^ "{ hero { name friends @include(if: $x) { id } height @skip(if: $y) } }"
      val d7 = G.parse src7
      val () =
        check "@include on a field with sub-selection"
          (case d7 of
               [ G.OperationDefinition { selectionSet =
                  [ G.Field { selectionSet =
                      [ G.Field { name = "name", ... },
                        G.Field { name = "friends",
                                  directives = [ { name = "include",
                                                   arguments = [("if", G.VVar "x")] } ],
                                  ... },
                        G.Field { name = "height",
                                  directives = [ { name = "skip", ... } ], ... } ],
                      ... } ], ... } ] => true
             | _ => false)
      val () = check "round-trips" (roundTrips src7)

      (* ---------- 8. complex argument values ---------- *)
      val () = section "arguments: list / object / enum / null / float"
      val src8 =
        "{ search(filter: {ids: [1, 2, 3], tag: ENABLED, note: null, "
        ^ "ratio: 3.14, big: 1.5e3, neg: -2}) { id } }"
      val d8 = G.parse src8
      val () =
        check "nested object/list/enum/null/float argument"
          (case d8 of
               [ G.OperationDefinition { selectionSet =
                  [ G.Field { name = "search",
                              arguments = [ ("filter",
                                  G.VObject
                                    [ ("ids", G.VList [G.VInt 1, G.VInt 2, G.VInt 3]),
                                      ("tag", G.VEnum "ENABLED"),
                                      ("note", G.VNull),
                                      ("ratio", G.VFloat _),
                                      ("big", G.VFloat _),
                                      ("neg", G.VInt ~2) ]) ],
                              ... } ], ... } ] => true
             | _ => false)
      val () = check "round-trips" (roundTrips src8)

      (* ---------- 9. default values & list/nonnull types ---------- *)
      val () = section "variable default values and list types"
      val src9 =
        "query Q($n: Int = 10, $tags: [String!]! = [\"a\", \"b\"]) "
        ^ "{ items(first: $n, tags: $tags) { id } }"
      val d9 = G.parse src9
      val () =
        check "defaults and [String!]! type"
          (case d9 of
               [ G.OperationDefinition { variableDefinitions =
                  [ { variable = "n", ty = G.TNamed "Int",
                      defaultValue = SOME (G.VInt 10) },
                    { variable = "tags",
                      ty = G.TNonNull (G.TList (G.TNonNull (G.TNamed "String"))),
                      defaultValue =
                        SOME (G.VList [G.VString "a", G.VString "b"]) } ], ... } ] => true
             | _ => false)
      val () = check "round-trips" (roundTrips src9)

      (* ---------- 10. comments and commas are ignored ---------- *)
      val () = section "comments and commas insignificant"
      val src10 =
        "# leading comment\n"
        ^ "query Q {\n"
        ^ "  hero(a: 1, b: 2) { # trailing\n"
        ^ "    name, id\n"
        ^ "  }\n"
        ^ "}\n"
      val () =
        check "comments/commas tolerated, args preserved"
          (case G.parse src10 of
               [ G.OperationDefinition { name = SOME "Q", selectionSet =
                  [ G.Field { name = "hero",
                              arguments = [("a", G.VInt 1), ("b", G.VInt 2)],
                              selectionSet =
                                [ G.Field { name = "name", ... },
                                  G.Field { name = "id", ... } ], ... } ], ... } ] => true
             | _ => false)
      val () = check "round-trips" (roundTrips src10)

      (* ---------- 11. printer output is stable ---------- *)
      val () = section "printDocument canonical form"
      val () =
        checkString "hero query pretty-prints canonically"
          ("{\n  hero {\n    name\n    friends {\n      name\n    }\n  }\n}",
           G.printDocument (G.parse src1))
      val () =
        checkString "named query pretty-prints canonically"
          ("query Hero($ep: Episode!) {\n  hero(episode: $ep) {\n    name\n  }\n}",
           G.printDocument (G.parse src2))

      (* ---------- 12. JSON bridge ---------- *)
      val () = section "valueToJson / jsonToValue"
      val v = G.VObject [ ("a", G.VInt 1),
                          ("b", G.VList [G.VBool true, G.VNull, G.VString "x"]),
                          ("c", G.VEnum "GREEN") ]
      val () =
        checkString "valueToJson serializes (enum -> string)"
          ("{\"a\":1,\"b\":[true,null,\"x\"],\"c\":\"GREEN\"}",
           JsonPretty.toString (G.valueToJson v))
      val () =
        check "jsonToValue inverts the JSON-representable subset"
          (G.valueEq (G.jsonToValue (G.valueToJson (G.VList [G.VInt 1, G.VString "y"])),
                      G.VList [G.VInt 1, G.VString "y"]))

      (* ---------- large integers (arbitrary precision) ----------
         VInt carries IntInf, so a big literal parses and prints losslessly and
         identically on MLton (32-bit default int) and Poly/ML (63-bit) instead
         of crashing on the old unchecked Int.fromString. *)
      val () = section "large integers"
      val () = check "large int literal parses + prints losslessly"
                 (let val doc = G.parse "{ f(x: 123456789012345678901234567890) }"
                  in String.isSubstring "123456789012345678901234567890"
                       (G.printDocument doc)
                  end)
      val hugeI = valOf (IntInf.fromString "1700000000000")  (* ms timestamp, > 2^31 *)
      val () = check "large VInt serializes to JSON losslessly"
                 (JsonPretty.toString (G.valueToJson (G.VInt hugeI)) = "1700000000000")
      val () = check "large VInt round-trips through the JSON bridge"
                 (G.valueEq (G.jsonToValue (G.valueToJson (G.VInt hugeI)), G.VInt hugeI))

      (* ---------- 13. error handling ---------- *)
      val () = section "errors"
      val () = checkRaises "parse raises on garbage" (fn () => G.parse "{ a b")
      val () = checkBool "parseOpt NONE on garbage" (true, not (isSome (G.parseOpt "}{")))
      val () = checkBool "parseOpt SOME on valid" (true, isSome (G.parseOpt "{ a }"))

      (* The one argument value of `{ f(x: <lit>) }`; NONE if it is rejected. *)
      fun argOf lit =
          case G.parseOpt ("{ f(x: " ^ lit ^ ") }") of
              SOME [ G.OperationDefinition { selectionSet =
                [ G.Field { arguments = [ (_, v) ], ... } ], ... } ] => SOME v
            | _ => NONE
      fun argIs name (lit, v) =
          check name (case argOf lit of SOME w => G.valueEq (v, w) | NONE => false)
      fun sameParse (s1, s2) =
          case (G.parseOpt s1, G.parseOpt s2) of
              (SOME d1, SOME d2) => G.documentEq (d1, d2)
            | _ => false
      fun rejects name src = checkBool name (false, isSome (G.parseOpt src))
      fun rejectsArg name lit = rejects name ("{ f(x: " ^ lit ^ ") }")
      fun docWith v =
          [ G.OperationDefinition
              { operation = G.Query, name = NONE, variableDefinitions = [],
                directives = [],
                selectionSet =
                  [ G.Field { alias = NONE, name = "f", arguments = [ ("x", v) ],
                              directives = [], selectionSet = [] } ] } ]
      fun printsArg name (v, lit) =
          checkString name ("{\n  f(x: " ^ lit ^ ")\n}", G.printDocument (docWith v))
      fun raisesGraphQL name f =
          check name ((ignore (f ()); false) handle G.GraphQLError _ => true)

      (* ---------- 14. \u escapes are UTF-8 ---------- *)
      val () = section "unicode escapes"
      val () = argIs "ASCII" ("\"\\u0041\\u007f\"", G.VString "A\127")
      val () = argIs "two bytes" ("\"\\u0080\\u00e9\\u07FF\"",
                                  G.VString "\194\128\195\169\223\191")
      val () = argIs "three bytes" ("\"\\u0800\\u4e2d\\uFFFF\"",
                                    G.VString "\224\160\128\228\184\173\239\191\191")
      val () = argIs "surrogate pair" ("\"\\uD83D\\uDE00\"", G.VString "\240\159\152\128")
      val () = argIs "first and last surrogate pairs"
                     ("\"\\uD800\\uDC00\\uDBFF\\uDFFF\"",
                      G.VString "\240\144\128\128\244\143\191\191")
      val () = rejectsArg "lone high surrogate" "\"\\uD83D\""
      val () = rejectsArg "lone low surrogate" "\"\\uDE00\""
      val () = rejectsArg "high surrogate before a non-surrogate" "\"\\uD83D\\u0041\""
      val () = check "escaped text round-trips" (roundTrips "{ f(s: \"\\u4e2d\\uD83D\\uDE00\") }")

      (* ---------- 15. raw characters in strings ---------- *)
      val () = section "string source characters"
      val () = argIs "raw tab" ("\"a\tb\"", G.VString "a\tb")
      val () = argIs "raw U+007F" ("\"a\127b\"", G.VString "a\127b")
      val () = rejectsArg "raw newline" "\"a\nb\""
      val () = rejectsArg "raw carriage return" "\"a\rb\""
      val () = rejectsArg "raw U+0001" "\"a\001b\""

      (* ---------- 16. byte order mark ---------- *)
      val () = section "byte order mark"
      val () = check "leading BOM ignored"
                 (sameParse ("\239\187\191{ a }", "{ a }"))
      val () = check "BOM between tokens ignored"
                 (sameParse ("{ a\239\187\191b }", "{ a b }"))
      val () = rejects "part of a BOM is not ignored" "\239\187{ a }"

      (* ---------- 17. numbers end where they should ---------- *)
      val () = section "number lookahead"
      val () = rejectsArg "leading zero" "[01]"
      val () = rejectsArg "negative leading zero" "[-01]"
      val () = rejectsArg "int then name" "[123abc]"
      val () = rejectsArg "int then underscore" "[1_000]"
      val () = rejectsArg "float then name" "[1.5x]"
      val () = rejectsArg "float then dot" "[1.5.2]"
      val () = argIs "separated numbers are still a list"
                     ("[0 1,2#c\n3 4.5]",
                      G.VList [G.VInt 0, G.VInt 1, G.VInt 2, G.VInt 3, G.VFloat 4.5])

      (* ---------- 18. variable defaults are constants ---------- *)
      val () = section "constant default values"
      val () = rejects "variable as a default" "query Q($a: Int = $b) { a }"
      val () = rejects "variable inside a list default" "query Q($a: [Int] = [1, $b]) { a }"
      val () = rejects "variable inside an object default" "query Q($a: I = {k: [$b]}) { a }"
      val () = check "constant defaults still parse"
                 (roundTrips "query Q($a: I = {k: [1, E, null]}) { a }")
      val () = argIs "variables inside argument values still parse"
                     ("[{k: $b}]", G.VList [G.VObject [("k", G.VVar "b")]])

      (* ---------- 19. floats print and compare exactly ---------- *)
      val () = section "floats"
      val () = List.app (fn (r, lit) => printsArg ("prints " ^ lit) (G.VFloat r, lit))
                 [ (0.1234567890123456, "0.1234567890123456"),
                   (0.1, "0.1"), (~2.5, "-2.5"), (1500.0, "1500.0"),
                   (100000.0, "100000.0"), (123456789012.0, "123456789012.0"),
                   (1234567890123.0, "1234567890123.0"), (1E12, "1E12"),
                   (0.0001, "0.0001"), (0.00001, "1E-5"), (~1.5E~7, "-1.5E-7"),
                   (1.7976931348623157E308, "1.7976931348623157E308"),
                   (0.0, "0.0") ]
      val () = check "printed floats re-parse to the same real"
                 (List.all
                    (fn r =>
                       case G.parse (G.printDocument (docWith (G.VFloat r))) of
                           [ G.OperationDefinition { selectionSet =
                             [ G.Field { arguments = [ (_, G.VFloat x) ], ... } ], ... } ] =>
                               Real.== (x, r)
                         | _ => false)
                    [ 1.0 / 3.0, ~2.0 / 3.0, 0.1 + 0.2, 1E15 + 0.3, 1E22 / 7.0,
                      1E~300 / 3.0, 1E300 / 7.0 ])
      val () = checkBool "floats within the epsilon are equal"
                 (true, G.valueEq (G.VFloat (0.1 + 0.2), G.VFloat 0.3))
      val () = checkBool "floats outside the epsilon are not equal"
                 (false, G.valueEq (G.VFloat 0.30000001, G.VFloat 0.3))
      val () = checkBool "nearby floats print differently"
                 (false, G.printDocument (docWith (G.VFloat 0.1234567890123456))
                         = G.printDocument (docWith (G.VFloat 0.123456789012)))
      val inf = 1.0 / 0.0
      val () = checkBool "infinity equals only itself"
                 (true, G.valueEq (G.VFloat inf, G.VFloat inf)
                        andalso not (G.valueEq (G.VFloat inf, G.VFloat 1.0))
                        andalso not (G.valueEq (G.VFloat inf, G.VFloat (~inf))))
      val () = check "NaN equals NaN" (G.valueEq (G.VFloat (inf - inf), G.VFloat (inf - inf)))
      val () = raisesGraphQL "printing infinity raises"
                 (fn () => G.printDocument (docWith (G.VFloat inf)))
      val () = raisesGraphQL "printing NaN raises"
                 (fn () => G.printDocument (docWith (G.VList [G.VFloat (inf - inf)])))
      val () = argIs "exponent signs" ("[1e+5, 1E5, 15e-1]",
                                       G.VList [G.VFloat 1E5, G.VFloat 1E5, G.VFloat 1.5])
      val () = rejectsArg "literal too large for a real" "1e999"
      val () = raisesGraphQL "very long exponent raises GraphQLError"
                 (fn () => G.parse "{ f(x: -1e99999999999999999999) }")
      val () = argIs "very long negative exponent is zero"
                     ("1e-99999999999999999999", G.VFloat 0.0)
      val () = argIs "zero with a very long exponent is zero"
                     ("0.0e99999999999999999999", G.VFloat 0.0)
      (* Poly/ML 5.9.2 reads these decimals as half their value. *)
      fun isExactly name (lit, e) =
          check name (case argOf lit of
                          SOME (G.VFloat r) => Real.== (r, Math.pow (2.0, e)) | _ => false)
      val () = isExactly "reads 2^-52" ("2.220446049250313e-16", ~52.0)
      val () = isExactly "reads 2^63" ("9223372036854775808.0", 63.0)
      val () = checkBool "prints 2^-52 in 16 digits"
                 (true, String.isSubstring "2.220446049250313E-16"
                          (G.printDocument (docWith (G.VFloat (Math.pow (2.0, ~52.0))))))
    in
      Harness.run ()
    end

  val run = runAll
end
