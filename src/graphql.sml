(* graphql.sml -- GraphQL executable-document parser, AST and pretty-printer,
   built on the vendored sml-parsec `CharParsec` combinators. The JSON value
   bridge uses the vendored sml-json `Json` structure. *)

structure Graphql :> GRAPHQL =
struct
  (* ===================== AST ===================== *)
  datatype value =
      VVar    of string
    | VInt    of IntInf.int
    | VFloat  of real
    | VString of string
    | VBool   of bool
    | VNull
    | VEnum   of string
    | VList   of value list
    | VObject of (string * value) list

  datatype ty =
      TNamed   of string
    | TList    of ty
    | TNonNull of ty

  type argument = string * value
  type directive = { name : string, arguments : argument list }

  datatype selection =
      Field of
        { alias        : string option
        , name         : string
        , arguments    : argument list
        , directives   : directive list
        , selectionSet : selection list }
    | FragmentSpread of
        { name : string, directives : directive list }
    | InlineFragment of
        { typeCondition : string option
        , directives    : directive list
        , selectionSet  : selection list }

  type variableDefinition =
    { variable : string, ty : ty, defaultValue : value option }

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

  exception GraphQLError of string

  (* ===================== parser ===================== *)
  local
    open CharParsec
    infix 1 >>= >>
    infix 1 <*
    infix 4 <*> <$>
    infixr 1 <|>
    infix 0 <?>

    (* ---- ignored tokens: whitespace, commas and `#` comments ---- *)
    fun isIgn c =
        c = #" " orelse c = #"\t" orelse c = #"\n" orelse c = #"\r" orelse c = #","
    val lineComment =
        char #"#" >> many (sat (fn c => c <> #"\n" andalso c <> #"\r")) >> return ()
    val ignored =
        skipMany ((sat isIgn >> return ()) <|> lineComment)

    (* A lexeme eats trailing ignored tokens, so parsers compose under choice. *)
    fun lexeme p = p <* ignored
    fun punct s = lexeme (string s) >> return ()

    (* ---- names: /[_A-Za-z][_0-9A-Za-z]*/ ---- *)
    fun isNameStart c = Char.isAlpha c orelse c = #"_"
    fun isNameCont  c = Char.isAlphaNum c orelse c = #"_"
    val rawName =
        sat isNameStart >>= (fn c =>
        many (sat isNameCont) >>= (fn cs =>
          return (implode (c :: cs))))
    val name = lexeme rawName

    (* A keyword is an exact name; backtracks if the name differs. *)
    fun keyword s =
        try (lexeme rawName >>= (fn n =>
              if n = s then return () else fail ("expected keyword " ^ s)))

    (* ---- numbers ---- *)
    val nzDigit = sat (fn c => c >= #"1" andalso c <= #"9")
    val intPart =
        (char #"0" >> return "0")
        <|> (nzDigit >>= (fn d => many digit >>= (fn ds => return (implode (d :: ds)))))
    val fracPart =
        (char #"." >> many1 digit >>= (fn ds => return ("." ^ implode ds)))
        <|> return ""
    val expPart =
        ((oneOf "eE") >>= (fn e =>
         option "" ((oneOf "+-") >>= (fn s => return (str s))) >>= (fn sgn =>
         many1 digit >>= (fn ds =>
           return (str e ^ sgn ^ implode ds)))))
        <|> return ""
    (* GraphQL writes negatives with '-'; SML's readers want '~'. *)
    fun toSml s = String.implode (List.map (fn #"-" => #"~" | c => c) (String.explode s))
    val pNumber =
        lexeme (option "" (char #"-" >> return "-") >>= (fn sgn =>
                intPart >>= (fn ip =>
                fracPart >>= (fn fp =>
                expPart  >>= (fn ep =>
                  (* Integers are arbitrary precision (IntInf), so a large
                     literal parses losslessly and identically on MLton (32-bit
                     default int) and Poly/ML (63-bit) instead of raising
                     Overflow. The NONE arms are unreachable given the grammar
                     but handled totally so no unchecked valOf is on the path. *)
                  if fp = "" andalso ep = ""
                  then (case IntInf.fromString (toSml (sgn ^ ip)) of
                            SOME n => return (VInt n)
                          | NONE => fail "invalid integer literal")
                  else (case Real.fromString (toSml (sgn ^ ip ^ fp ^ ep)) of
                            SOME r => return (VFloat r)
                          | NONE => fail "invalid float literal"))))))

    (* ---- strings ---- *)
    val hexDigit = sat Char.isHexDigit
    fun hexVal c =
        if c >= #"0" andalso c <= #"9" then ord c - ord #"0"
        else if c >= #"a" andalso c <= #"f" then ord c - ord #"a" + 10
        else ord c - ord #"A" + 10
    val sNormal =
        sat (fn c => c <> #"\"" andalso c <> #"\\" andalso not (Char.isCntrl c))
    val sEscaped =
        char #"\\" >>
        ((char #"\"" >> return #"\"")
         <|> (char #"\\" >> return #"\\")
         <|> (char #"/"  >> return #"/")
         <|> (char #"b"  >> return #"\b")
         <|> (char #"f"  >> return #"\f")
         <|> (char #"n"  >> return #"\n")
         <|> (char #"r"  >> return #"\r")
         <|> (char #"t"  >> return #"\t")
         <|> (char #"u" >> count 4 hexDigit >>= (fn hs =>
                return (chr (List.foldl (fn (c, a) => a * 16 + hexVal c) 0 hs mod 256)))))
    val pStringRaw =
        lexeme (char #"\"" >> many (sEscaped <|> sNormal) >>= (fn cs =>
                char #"\"" >> return (implode cs)))
    val pStringV = pStringRaw >>= (fn s => return (VString s))

    (* ---- variables ---- *)
    val varName = lexeme (char #"$" >> rawName)
    val pVar = varName >>= (fn v => return (VVar v))

    (* ---- name-like values: true / false / null / enum ---- *)
    val pNameValue =
        name >>= (fn n =>
          return (case n of
                      "true"  => VBool true
                    | "false" => VBool false
                    | "null"  => VNull
                    | _       => VEnum n))

    (* ---- recursive value group ---- *)
    fun pValue () =
        choice [ pVar, pNumber, pStringV, pNameValue, pListV (), pObjectV () ]
    and pListV () =
        between (punct "[") (punct "]") (many (delay pValue)) >>= (fn xs =>
          return (VList xs))
    and pObjectV () =
        between (punct "{") (punct "}") (many (delay pObjField)) >>= (fn fs =>
          return (VObject fs))
    and pObjField () =
        name >>= (fn k => punct ":" >> delay pValue >>= (fn v => return (k, v)))

    (* ---- arguments & directives ---- *)
    fun pArgument () =
        name >>= (fn n => punct ":" >> delay pValue >>= (fn v => return (n, v)))
    val argumentsOpt =
        option [] (between (punct "(") (punct ")") (many1 (delay pArgument)))
    fun pDirective () =
        punct "@" >> name >>= (fn n =>
        argumentsOpt >>= (fn args =>
          return { name = n, arguments = args }))
    val directives = many (pDirective ())

    (* ---- type references ---- *)
    fun pType () =
        pTypeBase () >>= (fn t => option t (punct "!" >> return (TNonNull t)))
    and pTypeBase () =
        (name >>= (fn n => return (TNamed n)))
        <|> (between (punct "[") (punct "]") (delay pType) >>= (fn t => return (TList t)))

    (* ---- selections ---- *)
    val fragmentName =
        try (name >>= (fn n =>
              if n = "on" then fail "fragment name may not be `on`" else return n))
    fun pSelectionSet () =
        between (punct "{") (punct "}") (many1 (delay pSelection))
    and pSelection () =
        pFragment () <|> pField ()
    and pField () =
        name >>= (fn n1 =>
          ((punct ":" >> name) >>= (fn n2 => return (SOME n1, n2)))
          <|> return (NONE, n1)) >>= (fn (alias, fname) =>
        argumentsOpt >>= (fn args =>
        directives   >>= (fn dirs =>
        option [] (delay pSelectionSet) >>= (fn ss =>
          return (Field { alias = alias, name = fname, arguments = args,
                          directives = dirs, selectionSet = ss })))))
    and pFragment () =
        punct "..." >>
        ( (keyword "on" >> name >>= (fn tc =>
             directives >>= (fn ds =>
             pSelectionSet () >>= (fn ss =>
               return (InlineFragment { typeCondition = SOME tc,
                                        directives = ds, selectionSet = ss })))))
          <|> (fragmentName >>= (fn n =>
                 directives >>= (fn ds =>
                   return (FragmentSpread { name = n, directives = ds }))))
          <|> (directives >>= (fn ds =>
                 pSelectionSet () >>= (fn ss =>
                   return (InlineFragment { typeCondition = NONE,
                                            directives = ds, selectionSet = ss })))) )

    (* ---- variable definitions ---- *)
    fun pVarDef () =
        varName >>= (fn v =>
        punct ":" >> pType () >>= (fn t =>
        option NONE (punct "=" >> delay pValue >>= (fn d => return (SOME d))) >>= (fn dv =>
          return { variable = v, ty = t, defaultValue = dv })))
    val pVarDefs =
        option [] (between (punct "(") (punct ")") (many1 (delay pVarDef)))

    (* ---- operations & fragments ---- *)
    val pOpType =
        (keyword "query" >> return Query)
        <|> (keyword "mutation" >> return Mutation)
        <|> (keyword "subscription" >> return Subscription)

    val pOpDef =
        (pOpType >>= (fn ot =>
         option NONE (name >>= (fn n => return (SOME n))) >>= (fn nm =>
         pVarDefs >>= (fn vds =>
         directives >>= (fn ds =>
         pSelectionSet () >>= (fn ss =>
           return (OperationDefinition { operation = ot, name = nm,
                                         variableDefinitions = vds,
                                         directives = ds, selectionSet = ss })))))))
        <|> (pSelectionSet () >>= (fn ss =>
               return (OperationDefinition { operation = Query, name = NONE,
                                             variableDefinitions = [], directives = [],
                                             selectionSet = ss })))

    val pFragDef =
        keyword "fragment" >> fragmentName >>= (fn n =>
        keyword "on" >> name >>= (fn tc =>
        directives >>= (fn ds =>
        pSelectionSet () >>= (fn ss =>
          return (FragmentDefinition { name = n, typeCondition = tc,
                                       directives = ds, selectionSet = ss })))))

    val pDefinition = pFragDef <|> pOpDef
    val docParser = ignored >> many1 pDefinition <* eof
  in
    fun parseOpt s =
        case runParser docParser s of
            Ok d => SOME d
          | Err _ => NONE
    fun parse s =
        case runParser docParser s of
            Ok d => d
          | Err e => raise GraphQLError (errorToString e)
  end

  (* ===================== pretty-printer ===================== *)
  local
    fun fixSign s =
        if String.size s > 0 andalso String.sub (s, 0) = #"~"
        then "-" ^ String.extract (s, 1, NONE)
        else s
    fun escChar c =
        case c of
            #"\"" => "\\\"" | #"\\" => "\\\\"
          | #"\b" => "\\b"  | #"\f" => "\\f"
          | #"\n" => "\\n"  | #"\r" => "\\r" | #"\t" => "\\t"
          | _ =>
              if Char.isCntrl c
              then "\\u" ^ StringCvt.padLeft #"0" 4
                            (String.map Char.toLower (Int.fmt StringCvt.HEX (ord c)))
              else String.str c
    fun quote s = "\"" ^ String.concat (List.map escChar (String.explode s)) ^ "\""

    (* Force a decimal point / exponent so the literal re-parses as a float;
       translate SML's `~` sign (mantissa and exponent) to GraphQL's `-`. *)
    fun fmtFloat r =
        let
          val s = Real.fmt (StringCvt.GEN NONE) r
          val s = if CharVector.exists (fn c => c = #"." orelse c = #"E" orelse c = #"e") s
                  then s else s ^ ".0"
        in
          String.implode (List.map (fn #"~" => #"-" | c => c) (String.explode s))
        end

    fun pValue v =
        case v of
            VVar s    => "$" ^ s
          | VInt n    => fixSign (IntInf.toString n)
          | VFloat r  => fmtFloat r
          | VString s => quote s
          | VBool b   => if b then "true" else "false"
          | VNull     => "null"
          | VEnum s   => s
          | VList xs  => "[" ^ String.concatWith ", " (List.map pValue xs) ^ "]"
          | VObject f =>
              "{" ^ String.concatWith ", "
                      (List.map (fn (k, v) => k ^ ": " ^ pValue v) f) ^ "}"

    fun pArgs [] = ""
      | pArgs args =
          "(" ^ String.concatWith ", "
                  (List.map (fn (n, v) => n ^ ": " ^ pValue v) args) ^ ")"
    fun pDir ({ name, arguments } : directive) = "@" ^ name ^ pArgs arguments
    fun pDirs ds = String.concat (List.map (fn d => " " ^ pDir d) ds)

    fun indent n = String.concat (List.tabulate (n, fn _ => "  "))

    fun pSelSet depth ss =
        "{\n"
        ^ String.concatWith "\n" (List.map (pSel (depth + 1)) ss)
        ^ "\n" ^ indent depth ^ "}"
    and pSel depth sel =
        indent depth ^
        (case sel of
             Field { alias, name, arguments, directives, selectionSet } =>
               (case alias of SOME a => a ^ ": " | NONE => "")
               ^ name ^ pArgs arguments ^ pDirs directives
               ^ (case selectionSet of [] => "" | _ => " " ^ pSelSet depth selectionSet)
           | FragmentSpread { name, directives } =>
               "..." ^ name ^ pDirs directives
           | InlineFragment { typeCondition, directives, selectionSet } =>
               "..."
               ^ (case typeCondition of SOME t => " on " ^ t | NONE => "")
               ^ pDirs directives ^ " " ^ pSelSet depth selectionSet)

    fun pType (TNamed n)   = n
      | pType (TList t)    = "[" ^ pType t ^ "]"
      | pType (TNonNull t) = pType t ^ "!"

    fun pVarDef ({ variable, ty, defaultValue } : variableDefinition) =
        "$" ^ variable ^ ": " ^ pType ty
        ^ (case defaultValue of SOME v => " = " ^ pValue v | NONE => "")
    fun pVarDefs [] = ""
      | pVarDefs vds =
          "(" ^ String.concatWith ", " (List.map pVarDef vds) ^ ")"

    fun pOpType Query = "query" | pOpType Mutation = "mutation"
      | pOpType Subscription = "subscription"

    fun pDef (OperationDefinition { operation, name, variableDefinitions, directives,
                                    selectionSet }) =
          if operation = Query andalso not (isSome name)
             andalso null variableDefinitions andalso null directives
          then pSelSet 0 selectionSet
          else pOpType operation
               ^ (case name of SOME n => " " ^ n | NONE => "")
               ^ pVarDefs variableDefinitions ^ pDirs directives
               ^ " " ^ pSelSet 0 selectionSet
      | pDef (FragmentDefinition { name, typeCondition, directives, selectionSet }) =
          "fragment " ^ name ^ " on " ^ typeCondition
          ^ pDirs directives ^ " " ^ pSelSet 0 selectionSet
  in
    fun printDocument defs = String.concatWith "\n\n" (List.map pDef defs)
  end

  (* ===================== real-aware equality ===================== *)
  fun listEq eq (xs, ys) =
      List.length xs = List.length ys andalso ListPair.all eq (xs, ys)

  fun realEq (a, b) =
      Real.== (a, b) orelse Real.abs (a - b) <= 1.0E~9 * (Real.abs a + Real.abs b + 1.0)

  fun valueEq (a, b) =
      case (a, b) of
          (VVar x, VVar y)       => x = y
        | (VInt x, VInt y)       => x = y
        | (VFloat x, VFloat y)   => realEq (x, y)
        | (VString x, VString y) => x = y
        | (VBool x, VBool y)     => x = y
        | (VNull, VNull)         => true
        | (VEnum x, VEnum y)     => x = y
        | (VList xs, VList ys)   => listEq valueEq (xs, ys)
        | (VObject xs, VObject ys) => listEq fieldEq (xs, ys)
        | _ => false
  and fieldEq ((k1, v1), (k2, v2)) = k1 = k2 andalso valueEq (v1, v2)

  fun argEq ((k1, v1), (k2, v2)) = k1 = k2 andalso valueEq (v1, v2)
  fun dirEq ({ name = n1, arguments = a1 } : directive,
             { name = n2, arguments = a2 } : directive) =
      n1 = n2 andalso listEq argEq (a1, a2)
  fun dirsEq (a, b) = listEq dirEq (a, b)

  fun tyEq (TNamed a, TNamed b)     = a = b
    | tyEq (TList a, TList b)       = tyEq (a, b)
    | tyEq (TNonNull a, TNonNull b) = tyEq (a, b)
    | tyEq _ = false

  fun selEq (Field f1, Field f2) =
        (#alias f1 = #alias f2)
        andalso (#name f1 = #name f2)
        andalso listEq argEq (#arguments f1, #arguments f2)
        andalso dirsEq (#directives f1, #directives f2)
        andalso listEq selEq (#selectionSet f1, #selectionSet f2)
    | selEq (FragmentSpread s1, FragmentSpread s2) =
        (#name s1 = #name s2) andalso dirsEq (#directives s1, #directives s2)
    | selEq (InlineFragment i1, InlineFragment i2) =
        (#typeCondition i1 = #typeCondition i2)
        andalso dirsEq (#directives i1, #directives i2)
        andalso listEq selEq (#selectionSet i1, #selectionSet i2)
    | selEq _ = false

  fun varDefEq (v1 : variableDefinition, v2 : variableDefinition) =
      (#variable v1 = #variable v2)
      andalso tyEq (#ty v1, #ty v2)
      andalso (case (#defaultValue v1, #defaultValue v2) of
                   (NONE, NONE) => true
                 | (SOME a, SOME b) => valueEq (a, b)
                 | _ => false)

  fun defEq (OperationDefinition o1, OperationDefinition o2) =
        (#operation o1 = #operation o2)
        andalso (#name o1 = #name o2)
        andalso listEq varDefEq (#variableDefinitions o1, #variableDefinitions o2)
        andalso dirsEq (#directives o1, #directives o2)
        andalso listEq selEq (#selectionSet o1, #selectionSet o2)
    | defEq (FragmentDefinition f1, FragmentDefinition f2) =
        (#name f1 = #name f2)
        andalso (#typeCondition f1 = #typeCondition f2)
        andalso dirsEq (#directives f1, #directives f2)
        andalso listEq selEq (#selectionSet f1, #selectionSet f2)
    | defEq _ = false

  fun documentEq (d1, d2) = listEq defEq (d1, d2)

  (* ===================== JSON bridge ===================== *)
  fun valueToJson v =
      case v of
          VInt n    => Json.JInt n
        | VFloat r  => Json.JReal r
        | VString s => Json.JStr s
        | VBool b   => Json.JBool b
        | VNull     => Json.JNull
        | VEnum s   => Json.JStr s
        | VVar s    => Json.JStr ("$" ^ s)
        | VList xs  => Json.JArr (List.map valueToJson xs)
        | VObject f => Json.JObj (List.map (fn (k, v) => (k, valueToJson v)) f)

  fun jsonToValue j =
      case j of
          Json.JNull    => VNull
        | Json.JBool b  => VBool b
        | Json.JInt n   => VInt n
        | Json.JReal r  => VFloat r
        | Json.JStr s   => VString s
        | Json.JArr xs  => VList (List.map jsonToValue xs)
        | Json.JObj f   => VObject (List.map (fn (k, v) => (k, jsonToValue v)) f)
end
