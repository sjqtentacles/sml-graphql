(* demo.sml -- parse a GraphQL operation, pretty-print it back canonically,
   show that the round-trip is structurally stable, and bridge an argument
   value to JSON. Deterministic: identical output on every run / both
   compilers. *)

structure G = Graphql

val src =
  "query HeroComparison($first: Int = 3) {\n\
  \  leftComparison: hero(episode: EMPIRE) {\n\
  \    ...comparisonFields\n\
  \  }\n\
  \  rightComparison: hero(episode: JEDI) {\n\
  \    ...comparisonFields\n\
  \  }\n\
  \}\n\
  \fragment comparisonFields on Character {\n\
  \  name\n\
  \  friendsConnection(first: $first) { totalCount edges { node { name } } }\n\
  \}"

val doc = G.parse src

val () = print "Parsed a GraphQL document with "
val () = print (Int.toString (List.length doc) ^ " definitions.\n\n")

val () = print "Canonical pretty-print:\n"
val () = print (G.printDocument doc ^ "\n\n")

val reprinted = G.parse (G.printDocument doc)
val () = print ("Round-trip structurally equal: "
                ^ Bool.toString (G.documentEq (doc, reprinted)) ^ "\n\n")

(* Bridge a GraphQL object value (enums become JSON strings) to JSON. *)
val v = G.VObject [ ("episode", G.VEnum "EMPIRE"),
                    ("ids", G.VList [G.VInt 1000, G.VInt 1002]),
                    ("includeName", G.VBool true),
                    ("nickname", G.VNull) ]
val () = print "GraphQL value as JSON:\n"
val () = print (JsonPretty.toString (G.valueToJson v) ^ "\n")
