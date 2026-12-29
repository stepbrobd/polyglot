open Schema

let format = 7

module Encode = struct
  let string s = `String s
  let list f xs = `List (List.map f xs)
  let number n = `Intlit (Int64.to_string n)
  let table f xs = `Assoc (List.map (fun (k, v) -> k, f v) xs)
  let optional key f value = Option.fold ~none:[] ~some:(fun v -> [ key, f v ]) value
  let host t = `Assoc [ "name", string t.language; "version", string t.version ]
  let source t = `Assoc (optional "url" string t.url @ [ "files", table string t.files ])

  let origin o =
    `Assoc
      ([ "path", string o.path; "line", `Int o.line ]
       @ (if o.last = o.line then [] else [ "last", `Int o.last ])
       @ optional "column" (fun c -> `Int c) o.column)
  ;;

  let terminal = function
    | Fixed word -> string word
    | Pattern pattern -> `Assoc [ "pattern", string pattern ]
    | Choices words -> `Assoc [ "choices", list string words ]
  ;;

  let types (s : signature) =
    let arg = Option.fold ~none:(string "any") ~some:string in
    ("args", list arg s.args) :: optional "result" string s.result
  ;;

  let grammar g =
    let signature (s : signature) =
      `Assoc
        ([ "symbol", string s.symbol; "tag", string s.tag ]
         @ types s
         @ [ "origin", origin s.origin ])
    in
    let branch p =
      let tag =
        if String.concat " " p.symbols = p.tag then [] else [ "tag", string p.tag ]
      in
      `Assoc (tag @ [ "symbols", list string p.symbols; "origin", origin p.origin ])
    in
    let text t =
      `Assoc
        ([ "string", string t.string; "comment", string t.comment; "stop", string t.stop ]
         @ optional "word" string t.word
         @ optional "terminator" string t.terminator)
    in
    `Assoc
      ([ "tokens", table terminal g.tokens; "rules", table (list branch) g.rules ]
       @ (if g.signatures = [] then [] else [ "signatures", list signature g.signatures ])
       @ optional "text" text g.text)
  ;;

  let flag name x = if x then [ name, `Bool true ] else []

  let length ?(min = 0) max =
    let lower = if min = 0 then [] else [ "min", `Int min ] in
    match lower @ optional "max" (fun n -> `Int n) max with
    | [] -> []
    | bounds -> [ "length", `Assoc bounds ]
  ;;

  let arg (name, kind) =
    let token key value = key, string value in
    let range (lo, hi) = `List [ number lo; number hi ] in
    let rec descriptor = function
      | Optional_arg { prefix; suffix; item } ->
        let tag, params = descriptor item in
        let affix key s = if s = "" then [] else [ token key s ] in
        ( tag
        , ("optional", `Assoc (affix "prefix" prefix @ affix "suffix" suffix)) :: params )
      | Or_token { item; tokens } ->
        let tag, params = descriptor item in
        tag, ("alternatives", list string tokens) :: params
      | Or_symbol item ->
        let tag, params = descriptor item in
        tag, ("symbol", `Bool true) :: params
      | Boolean { yes; no } -> "boolean", [ token "yes" yes; token "no" no ]
      | Integer ranges -> "integer", [ "ranges", list range ranges ]
      | Quoted { min_length; max_length; forbid } ->
        let exclude = if forbid = "" then [] else [ token "forbid" forbid ] in
        "quoted", length ~min:min_length (Some max_length) @ exclude
      | Enum tokens -> "enum", [ "tokens", list string tokens ]
      | Word -> "word", []
      | Escaped bare -> "escaped", optional "bare" string bare
      | Text bare -> "text", [ token "bare" bare ]
      | Braced -> "braced", []
      | Lexeme pattern -> "lexeme", [ token "pattern" pattern ]
      | Identifier { max_length; except } ->
        "identifier", length max_length @ optional "except" string except
      | Symbol targets -> "symbol", [ "targets", list string targets ]
      | Ip { family; prefix; zone } ->
        let family =
          match family with
          | Both -> []
          | V4 -> [ "family", `Int 4 ]
          | V6 -> [ "family", `Int 6 ]
        in
        let mode = function
          | Full -> string "full"
          | Compact -> string "compact"
        in
        "ip", family @ optional "prefix" mode prefix @ flag "zone" zone
      | Syntax start -> "syntax", [ token "start" start ]
      | Variant scope -> "variant", [ token "scope" scope ]
      | Series { scope; separator; terminator; text; min; max; additive } ->
        ( "series"
        , [ token "scope" scope
          ; token "separator" separator
          ; token "terminator" terminator
          ]
          @ length ~min max
          @ flag "text" text
          @ flag "additive" additive )
      | Block scope -> "block", [ token "scope" scope ]
    in
    let tag, params = descriptor kind in
    `Assoc (token "name" name :: token "kind" tag :: params)
  ;;

  let piece = function
    | Literal s -> string s
    | Argument arg -> `Assoc [ "arg", string arg ]
  ;;

  let language_fields t =
    let identifier spec =
      `Assoc (("pattern", string spec.pattern) :: optional "quote" string spec.quote)
    in
    optional "identifier" identifier t.identifier @ optional "resolve" string t.resolve
  ;;

  let doc d =
    `Assoc
      [ "text", string d.text
      ; "anchor", string d.anchor
      ; ( "relation"
        , string
            (match d.relation with
             | Direct -> "direct"
             | Enclosing -> "enclosing") )
      ; "origin", origin d.origin
      ]
  ;;

  let form (f : form) =
    [ "name", string f.name
    ; ( "cardinality"
      , string
          (match f.cardinality with
           | Optional -> "optional"
           | Many -> "many") )
    ; "args", list arg f.args
    ; "emit", list piece f.emit
    ; "origins", list origin f.origins
    ]
    @ optional "identity" string f.identity
    @ optional "assigns" string f.assigns
    @ optional "docs" doc f.docs
    @ optional "review" string f.review
  ;;

  let scope s = s.id, list (fun f -> `Assoc (form f)) s.forms

  let exclusion e =
    `Assoc
      ([ "scope", string e.scope
       ; "name", string e.name
       ; "reason", string e.reason
       ; "origin", origin e.origin
       ]
       @ if e.count = 1 then [] else [ "count", `Int e.count ])
  ;;
end

let encode schema =
  let t = data schema in
  let open Encode in
  `Assoc
    ([ "format", `Int format
     ; "compiler", string t.compiler
     ; "host", host t
     ; "source", source t
     ; "root", string t.root
     ; "scopes", `Assoc (List.map scope t.scopes)
     ; "excluded", list exclusion t.excluded
     ]
     @ optional "grammar" grammar t.grammar
     @ language_fields t)
;;

module Decode = struct
  open Json

  let items at f v = List.map f (list at v)

  let optional f = function
    | `Null -> None
    | v -> Some (f v)
  ;;

  let text r key = string key (r key)

  let identifier v =
    let r = record ~defaults:[ "quote", `Null ] "identifier" [ "pattern"; "quote" ] v in
    { pattern = text r "pattern"; quote = optional (string "quote") (r "quote") }
  ;;

  let origin v =
    let r =
      record
        ~defaults:[ "column", `Null; "last", `Null ]
        "origin"
        [ "path"; "line"; "last"; "column" ]
        v
    in
    let line = int "line" (r "line") in
    { path = text r "path"
    ; line
    ; last = Option.value ~default:line (optional (int "last") (r "last"))
    ; column = optional (int "column") (r "column")
    }
  ;;

  let grammar value =
    let r =
      record
        ~defaults:[ "signatures", `List []; "text", `Null ]
        "grammar"
        [ "tokens"; "rules"; "signatures"; "text" ]
        value
    in
    let token (name, value) =
      let kind =
        match value with
        | `String _ -> Fixed (string name value)
        | `Assoc [ ("pattern", pattern) ] -> Pattern (string name pattern)
        | `Assoc [ ("choices", choices) ] -> Choices (items name (string name) choices)
        | _ -> mismatch name "a literal, pattern or set of spellings" value
      in
      name, kind
    in
    let production lhs value =
      let get =
        record ~defaults:[ "tag", `Null ] lhs [ "tag"; "symbols"; "origin" ] value
      in
      let symbols = items lhs (string lhs) (get "symbols") in
      let tag =
        Option.value
          ~default:(String.concat " " symbols)
          (optional (string lhs) (get "tag"))
      in
      { tag; symbols; origin = origin (get "origin") }
    in
    let rule (name, choices) = name, items name (production name) choices in
    let signature value : signature =
      let at = "signature" in
      let r =
        record
          ~defaults:[ "result", `Null ]
          at
          [ "symbol"; "tag"; "args"; "result"; "origin" ]
          value
      in
      let arg v =
        match string at v with
        | "any" -> None
        | name -> Some name
      in
      { symbol = text r "symbol"
      ; tag = text r "tag"
      ; args = items at arg (r "args")
      ; result = optional (string at) (r "result")
      ; origin = origin (r "origin")
      }
    in
    let text value =
      let r =
        record
          ~defaults:[ "word", `Null; "terminator", `Null ]
          "text"
          [ "string"; "comment"; "stop"; "word"; "terminator" ]
          value
      in
      { string = text r "string"
      ; comment = text r "comment"
      ; stop = text r "stop"
      ; word = optional (string "word") (r "word")
      ; terminator = optional (string "terminator") (r "terminator")
      }
    in
    { tokens = List.map token (fields "tokens" (r "tokens"))
    ; rules = List.map rule (fields "rules" (r "rules"))
    ; signatures = items "signatures" signature (r "signatures")
    ; text = optional text (r "text")
    }
  ;;

  let arg id obj =
    let fields = fields id obj in
    let r = get id fields in
    let name = text r "name" in
    let at = id ^ "." ^ name in
    let range = function
      | `List [ lo; hi ] -> int64 at lo, int64 at hi
      | v -> mismatch at "a pair of bounds" v
    in
    let params, kind =
      match text r "kind" with
      | "boolean" -> [ "yes"; "no" ], Boolean { yes = text r "yes"; no = text r "no" }
      | "integer" -> [ "ranges" ], Integer (items at range (r "ranges"))
      | "quoted" ->
        let bound = record ~defaults:[ "min", `Int 0 ] at [ "min"; "max" ] (r "length") in
        let min_length = int at (bound "min")
        and max_length = int at (bound "max") in
        let params, forbid =
          match List.assoc_opt "forbid" fields with
          | None -> [ "length" ], ""
          | Some v -> [ "length"; "forbid" ], string at v
        in
        params, Quoted { min_length; max_length; forbid }
      | "enum" -> [ "tokens" ], Enum (items at (string at) (r "tokens"))
      | "word" -> [], Word
      | "escaped" ->
        (match List.assoc_opt "bare" fields with
         | Some v -> [ "bare" ], Escaped (Some (string at v))
         | None -> [], Escaped None)
      | "text" -> [ "bare" ], Text (text r "bare")
      | "braced" -> [], Braced
      | "lexeme" -> [ "pattern" ], Lexeme (text r "pattern")
      | "identifier" ->
        let max_length =
          match List.assoc_opt "length" fields with
          | None -> None
          | Some v -> Some (int at (record at [ "max" ] v "max"))
        in
        let except = Option.map (string at) (List.assoc_opt "except" fields) in
        ( List.filter (fun k -> List.mem_assoc k fields) [ "length"; "except" ]
        , Identifier { max_length; except } )
      | "symbol" -> [ "targets" ], Symbol (items at (string at) (r "targets"))
      | "ip" ->
        let family =
          match List.assoc_opt "family" fields with
          | None -> Both
          | Some (`Int 4) -> V4
          | Some (`Int 6) -> V6
          | Some v -> mismatch at "IP family 4 or 6" v
        in
        let prefix =
          match List.assoc_opt "prefix" fields with
          | None -> None
          | Some (`String "full") -> Some Full
          | Some (`String "compact") -> Some Compact
          | Some v -> mismatch at "full or compact prefix" v
        in
        let zone =
          Option.fold ~none:false ~some:(bool at) (List.assoc_opt "zone" fields)
        in
        ( List.filter (fun k -> List.mem_assoc k fields) [ "family"; "prefix"; "zone" ]
        , Ip { family; prefix; zone } )
      | "syntax" -> [ "start" ], Syntax (text r "start")
      | "variant" -> [ "scope" ], Variant (text r "scope")
      | "series" ->
        let extra =
          List.filter (fun k -> List.mem_assoc k fields) [ "text"; "length"; "additive" ]
        in
        let field key default f =
          Option.fold ~none:default ~some:f (List.assoc_opt key fields)
        in
        let bound =
          field "length" (Fun.const `Null) (fun v ->
            record ~defaults:[ "min", `Int 0; "max", `Null ] at [ "min"; "max" ] v)
        in
        ( "scope" :: "separator" :: "terminator" :: extra
        , Series
            { scope = text r "scope"
            ; separator = text r "separator"
            ; terminator = text r "terminator"
            ; text = field "text" false (bool at)
            ; min = Option.value ~default:0 (optional (int at) (bound "min"))
            ; max = optional (int at) (bound "max")
            ; additive = field "additive" false (bool at)
            } )
      | "block" -> [ "scope" ], Block (text r "scope")
      | kind -> Source.fail "%s has unknown kind %S" at kind
    in
    let params, kind =
      match List.assoc_opt "symbol" fields with
      | None -> params, kind
      | Some (`Bool true) -> "symbol" :: params, Or_symbol kind
      | Some v -> mismatch at "true for a constant reference" v
    in
    let params, kind =
      match List.assoc_opt "alternatives" fields with
      | None -> params, kind
      | Some tokens ->
        ( "alternatives" :: params
        , Or_token { item = kind; tokens = items at (string at) tokens } )
    in
    let params, kind =
      match List.assoc_opt "optional" fields with
      | None -> params, kind
      | Some value ->
        let r =
          record
            ~defaults:[ "prefix", `String ""; "suffix", `String "" ]
            at
            [ "prefix"; "suffix" ]
            value
        in
        ( "optional" :: params
        , Schema.optional ~prefix:(text r "prefix") ~suffix:(text r "suffix") kind )
    in
    exact at ("name" :: "kind" :: params) fields;
    name, kind
  ;;

  let piece id = function
    | `String s -> Literal s
    | `Assoc [ ("arg", arg) ] -> Argument (string id arg)
    | v -> mismatch id "a literal or one argument reference" v
  ;;

  let doc v =
    let r = record "docs" [ "text"; "anchor"; "origin"; "relation" ] v in
    let relation =
      match text r "relation" with
      | "direct" -> Direct
      | "enclosing" -> Enclosing
      | rel -> Source.fail "unknown documentation relation %S" rel
    in
    { text = text r "text"
    ; anchor = text r "anchor"
    ; origin = origin (r "origin")
    ; relation
    }
  ;;

  let form scope v =
    let r =
      record
        ~defaults:[ "assigns", `Null; "identity", `Null; "docs", `Null; "review", `Null ]
        scope
        [ "name"
        ; "assigns"
        ; "identity"
        ; "cardinality"
        ; "args"
        ; "emit"
        ; "docs"
        ; "review"
        ; "origins"
        ]
        v
    in
    let name = text r "name" in
    let id = scope ^ "." ^ name in
    let cardinality =
      match text r "cardinality" with
      | "optional" -> Optional
      | "many" -> Many
      | card -> Source.fail "%s has unknown cardinality %S" id card
    in
    { name
    ; cardinality
    ; identity = optional (string id) (r "identity")
    ; assigns = optional (string id) (r "assigns")
    ; args = items id (arg id) (r "args")
    ; emit = items id (piece id) (r "emit")
    ; docs = optional doc (r "docs")
    ; review = optional (string id) (r "review")
    ; origins = items id origin (r "origins")
    }
  ;;

  let scope (id, obj) = { id; forms = items id (form id) obj }

  let exclusion obj =
    let r =
      record
        ~defaults:[ "count", `Int 1 ]
        "exclusion"
        [ "scope"; "name"; "origin"; "reason"; "count" ]
        obj
    in
    { scope = text r "scope"
    ; name = text r "name"
    ; reason = text r "reason"
    ; count = int "count" (r "count")
    ; origin = origin (r "origin")
    }
  ;;

  let source obj =
    let r = record ~defaults:[ "url", `Null ] "source" [ "url"; "files" ] obj in
    let file (path, value) = path, string path value in
    optional (string "url") (r "url"), List.map file (fields "files" (r "files"))
  ;;

  let candidate obj =
    let revision = int "format" (get "schema" (fields "schema" obj) "format") in
    if revision <> format then Source.fail "unsupported schema format %d" revision;
    let r =
      record
        ~defaults:[ "resolve", `Null; "grammar", `Null; "identifier", `Null ]
        "schema"
        [ "format"
        ; "compiler"
        ; "host"
        ; "source"
        ; "root"
        ; "identifier"
        ; "resolve"
        ; "grammar"
        ; "scopes"
        ; "excluded"
        ]
        obj
    in
    let host = record "host" [ "name"; "version" ] (r "host") in
    let url, files = source (r "source") in
    { language = text host "name"
    ; version = text host "version"
    ; compiler = text r "compiler"
    ; url
    ; files
    ; root = text r "root"
    ; identifier = optional identifier (r "identifier")
    ; grammar = optional grammar (r "grammar")
    ; resolve = optional (string "resolve") (r "resolve")
    ; scopes = List.map scope (fields "scopes" (r "scopes"))
    ; excluded = items "excluded" exclusion (r "excluded")
    }
  ;;
end

let decode obj = Result.bind (Source.protect (fun () -> Decode.candidate obj)) check
