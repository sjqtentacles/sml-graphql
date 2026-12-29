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

  (* Real.fromString, but right on Poly/ML 5.9.2 for arm64 too: that returns
     half the value of many decimals that round to a power of two, such as
     2.220446049250313E~16 or 9223372036854775808.0. Text cut to 3 significant
     digits is not misread and is at most 1% low, which is enough to tell. Where
     Real.fromString is right this changes nothing. *)
  fun realFromString s =
    case Real.fromString s of
      NONE => NONE
    | SOME r =>
        if not (Real.== (Real.abs (#man (Real.toManExp r)), 0.5)) then SOME r
        else
          let
            fun cut (_, []) = []
              | cut (n, c :: cs) =
                  if c = #"e" orelse c = #"E" then c :: cs
                  else if not (Char.isDigit c) orelse (n = 0 andalso c = #"0")
                  then c :: cut (n, cs)
                  else (if n < 3 then c else #"0") :: cut (n + 1, cs)
          in
            case Real.fromString (String.implode (cut (0, String.explode s))) of
              SOME low => if Real.abs low > 1.5 * Real.abs r then SOME (2.0 * r) else SOME r
            | NONE => SOME r
          end

  (* ===================== parser ===================== *)
  local
    open CharParsec
    infix 1 >>= >>
    infix 1 <*
    infix 4 <*> <$>
    infixr 1 <|>
    infix 0 <?>

    (* ---- ignored tokens: whitespace, commas, `#` comments and the Unicode
       byte order mark U+FEFF (EF BB BF in UTF-8) ---- *)
    fun isIgn c =
        c = #" " orelse c = #"\t" orelse c = #"\n" orelse c = #"\r" orelse c = #","
    val lineComment =
        char #"#" >> many (sat (fn c => c <> #"\n" andalso c <> #"\r")) >> return ()
    val ignored =
        skipMany ((sat isIgn >> return ()) <|> lineComment
                  <|> (string "\239\187\191" >> return ()))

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

    (* The value of an unsigned float literal: digits, "" or "." digits, and
       "" or an exponent. NONE when it is too large to be a finite real. An
       exponent far outside the range of `real` is settled here, because some
       versions of Real.fromString raise Overflow on one. *)
    fun floatValue (ip, fp, ep) =
        let
          val mant = ip ^ fp
          val lim = IntInf.fromInt (String.size mant + 400)
          val expo =
              if ep = "" then 0
              else
                let val ds = String.extract (ep, 1, NONE)
                    val ds = if String.isPrefix "+" ds
                             then String.extract (ds, 1, NONE) else ds
                in Option.getOpt (IntInf.fromString (toSml ds), 0) end
        in
          if CharVector.all (fn c => c = #"0" orelse c = #".") mant then SOME 0.0
          else if IntInf.> (expo, lim) then NONE
          else if IntInf.< (expo, IntInf.~ lim) then SOME 0.0
          else
            case (realFromString (mant ^ "E" ^ IntInf.toString expo)
                  handle Overflow => NONE) of
                SOME r => if Real.isFinite r then SOME r else NONE
              | NONE => NONE
        end

    (* A number may not run into another digit, a '.' or a name: `01` and
       `123abc` are errors, not two tokens. *)
    val numberEnd =
        notFollowedBy (sat (fn c => Char.isDigit c orelse c = #"." orelse isNameStart c))
    val pNumber =
        lexeme (option "" (char #"-" >> return "-") >>= (fn sgn =>
                intPart >>= (fn ip =>
                fracPart >>= (fn fp =>
                expPart  >>= (fn ep =>
                numberEnd >>= (fn () =>
                  (* Integers are arbitrary precision (IntInf), so a large
                     literal parses losslessly and identically on MLton (32-bit
                     default int) and Poly/ML (63-bit) instead of raising
                     Overflow. The NONE arm is unreachable given the grammar
                     but handled totally so no unchecked valOf is on the path. *)
                  if fp = "" andalso ep = ""
                  then (case IntInf.fromString (toSml (sgn ^ ip)) of
                            SOME n => return (VInt n)
                          | NONE => fail "invalid integer literal")
                  else (case floatValue (ip, fp, ep) of
                            SOME r => return (VFloat (if sgn = "" then r else ~r))
                          | NONE => fail "float literal out of range")))))))

    (* ---- strings ---- *)
    val hexDigit = sat Char.isHexDigit
    fun hexVal c =
        if c >= #"0" andalso c <= #"9" then ord c - ord #"0"
        else if c >= #"a" andalso c <= #"f" then ord c - ord #"a" + 10
        else ord c - ord #"A" + 10
    val hex4 =
        count 4 hexDigit >>= (fn hs =>
          return (List.foldl (fn (c, a) => a * 16 + hexVal c) 0 hs))

    (* UTF-8 encoding of a code point in 0..0x10FFFF. *)
    fun utf8 cp =
        let
          fun cont n = chr (0x80 + n mod 64)
        in
          if cp < 0x80 then str (chr cp)
          else if cp < 0x800 then implode [chr (0xC0 + cp div 64), cont cp]
          else if cp < 0x10000 then
            implode [chr (0xE0 + cp div 4096), cont (cp div 64), cont cp]
          else
            implode [chr (0xF0 + cp div 262144), cont (cp div 4096),
                     cont (cp div 64), cont cp]
        end

    fun isHigh u = u >= 0xD800 andalso u <= 0xDBFF
    fun isLow u = u >= 0xDC00 andalso u <= 0xDFFF

    (* The part of \uXXXX after the `u`. An escaped high surrogate and the
       escaped low surrogate after it make one code point; a surrogate on its
       own is not a character and has no UTF-8 form, so it is an error. *)
    val unicodeEscape =
        hex4 >>= (fn u =>
          if isHigh u then
            char #"\\" >> char #"u" >> hex4 >>= (fn v =>
              if isLow v
              then return (utf8 (0x10000 + (u - 0xD800) * 1024 + (v - 0xDC00)))
              else fail "lone surrogate in \\u escape")
          else if isLow u then fail "lone surrogate in \\u escape"
          else return (utf8 u))

    (* Any source character but a quote, a backslash or a line terminator. Tab
       is the only control character below U+0020 that GraphQL source allows. *)
    val sNormal =
        sat (fn c => (c >= #" " orelse c = #"\t")
                     andalso c <> #"\"" andalso c <> #"\\") >>= (fn c => return (str c))
    val sEscaped =
        char #"\\" >>
        ((char #"\"" >> return "\"")
         <|> (char #"\\" >> return "\\")
         <|> (char #"/"  >> return "/")
         <|> (char #"b"  >> return "\b")
         <|> (char #"f"  >> return "\f")
         <|> (char #"n"  >> return "\n")
         <|> (char #"r"  >> return "\r")
         <|> (char #"t"  >> return "\t")
         <|> (char #"u"  >> unicodeEscape))
    val pStringRaw =
        lexeme (char #"\"" >> many (sEscaped <|> sNormal) >>= (fn cs =>
                char #"\"" >> return (String.concat cs)))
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

    (* ---- recursive value group ----
       `isConst` selects the grammar's Value[Const], which has no variables at
       any depth. *)
    fun pValue isConst () =
        choice ((if isConst then [] else [ pVar ])
                @ [ pNumber, pStringV, pNameValue, pListV isConst (), pObjectV isConst () ])
    and pListV isConst () =
        between (punct "[") (punct "]") (many (delay (pValue isConst))) >>= (fn xs =>
          return (VList xs))
    and pObjectV isConst () =
        between (punct "{") (punct "}") (many (delay (pObjField isConst))) >>= (fn fs =>
          return (VObject fs))
    and pObjField isConst () =
        name >>= (fn k => punct ":" >> delay (pValue isConst) >>= (fn v => return (k, v)))

    (* ---- arguments & directives ---- *)
    fun pArgument () =
        name >>= (fn n => punct ":" >> delay (pValue false) >>= (fn v => return (n, v)))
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
        option NONE (punct "=" >> delay (pValue true) >>= (fn d => return (SOME d))) >>= (fn dv =>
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

    (* A float literal that reads back as the same real: the fewest significant
       digits, from 12 up to 17, that do so. The digits come from StringCvt.SCI
       and are laid out here (with an exponent when it is below -4 or not below
       the digit count) because StringCvt.GEN lays them out differently on
       MLton and Poly/ML. GraphQL cannot write an infinity or a NaN. *)
    fun fmtFloat r =
        if not (Real.isFinite r) then
          raise GraphQLError "cannot print a non-finite float"
        else if Real.== (r, 0.0) then (if Real.signBit r then "-0.0" else "0.0")
        else
          let
            val a = Real.abs r
            fun digits n =
                let val s = Real.fmt (StringCvt.SCI (SOME (n - 1))) a
                in
                  if n >= 17 then (n, s)
                  else case realFromString s of
                           SOME x => if Real.== (x, a) then (n, s) else digits (n + 1)
                         | NONE => digits (n + 1)
                end
            val (n, s) = digits 12
            val (mant, rest) = Substring.splitl (fn c => c <> #"E") (Substring.full s)
            val e = Option.getOpt (Int.fromString (Substring.string (Substring.triml 1 rest)), 0)
            val ds = List.filter Char.isDigit (Substring.explode mant)
            fun trim (#"0" :: (cs as _ :: _)) = trim cs
              | trim cs = cs
            val ds = implode (List.rev (trim (List.rev ds)))
            val len = String.size ds
            fun zeros k = CharVector.tabulate (k, fn _ => #"0")
            val body =
                if e < ~4 orelse e >= n then
                  String.substring (ds, 0, 1)
                  ^ (if len > 1 then "." ^ String.extract (ds, 1, NONE) else "")
                  ^ "E" ^ fixSign (Int.toString e)
                else if e < 0 then "0." ^ zeros (~e - 1) ^ ds
                else if len <= e + 1 then ds ^ zeros (e + 1 - len) ^ ".0"
                else String.substring (ds, 0, e + 1) ^ "." ^ String.extract (ds, e + 1, NONE)
          in
            (if r < 0.0 then "-" else "") ^ body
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

  (* Equal within an epsilon. An infinity equals only itself: the epsilon would
     be infinite too. *)
  fun realEq (a, b) =
      Real.== (a, b)
      orelse (Real.isNan a andalso Real.isNan b)
      orelse (Real.isFinite a andalso Real.isFinite b
              andalso Real.abs (a - b) <= 1.0E~9 * (Real.abs a + Real.abs b + 1.0))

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
