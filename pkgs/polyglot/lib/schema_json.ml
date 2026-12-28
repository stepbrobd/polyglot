open Schema

let format = 1

module Encode = struct
  let string s = `String s
  let list f xs = `List (List.map f xs)
  let number n = `Intlit (Int64.to_string n)
  let table f xs = `Assoc (List.map (fun (k, v) -> k, f v) xs)

  let option f = function
    | None -> `Null
    | Some x -> f x
  ;;

  let build b =
    `Assoc
      [ "compiler", string b.compiler
      ; "recipe", `Int b.recipe
      ; "profile", option string b.profile
      ; "source_url", option string b.source_url
      ]
  ;;

  let origin o =
    let columns =
      match o.column with
      | None -> []
      | Some c -> [ "column", `Int c ]
    in
    `Assoc ([ "path", string o.path; "line", `Int o.line; "last", `Int o.last ] @ columns)
  ;;

  let arg (name, kind) =
    let token key value = key, string value in
    let range (lo, hi) = `List [ number lo; number hi ] in
    let rec descriptor = function
      | Optional_arg { prefix; item } ->
        let tag, params = descriptor item in
        tag, token "optional_prefix" prefix :: params
      | Or_token { item; tokens } ->
        let tag, params = descriptor item in
        tag, ("alternatives", list string tokens) :: params
      | Boolean { yes; no } -> "boolean", [ token "yes" yes; token "no" no ]
      | Integer ranges -> "integer", [ "ranges", list range ranges ]
      | Integer_expr { ranges; max_length } ->
        "integer_expr", [ "ranges", list range ranges; "max_length", `Int max_length ]
      | Quoted { allow_backslash; nonempty } ->
        "quoted", [ "allow_backslash", `Bool allow_backslash; "nonempty", `Bool nonempty ]
      | Enum tokens -> "enum", [ "tokens", list string tokens ]
      | Named_choice { tokens; tag; prefix; max_length } ->
        ( "named_choice"
        , [ "tokens", list string tokens
          ; token "tag" tag
          ; token "prefix" prefix
          ; "max_length", `Int max_length
          ] )
      | Parameters -> "parameters", []
      | Locals -> "locals", []
      | Commands finish ->
        ( "commands"
        , [ token
              "finish"
              (match finish with
               | Return -> "return"
               | Decision -> "decision")
          ] )
      | Word -> "word", []
      | Escaped -> "escaped", []
      | Braced -> "braced", []
      | Lexeme pattern -> "lexeme", [ token "pattern" pattern ]
      | Identifier { max_length } -> "identifier", [ "max_length", `Int max_length ]
      | Symbol { max_length; targets } ->
        "symbol", [ "max_length", `Int max_length; "targets", list string targets ]
      | Ipv4 -> "ipv4", []
      | Ipv6 -> "ipv6", []
      | Ip -> "ip", []
      | Network -> "network", []
      | Variant scope -> "variant", [ token "scope" scope ]
      | Series { scope; separator; terminator } ->
        ( "series"
        , [ token "scope" scope
          ; token "separator" separator
          ; token "terminator" terminator
          ] )
      | Block scope -> "block", [ token "scope" scope ]
    in
    let tag, params = descriptor kind in
    `Assoc (token "name" name :: token "kind" tag :: params)
  ;;

  let piece = function
    | Literal s -> string s
    | Argument arg -> `Assoc [ "arg", string arg ]
  ;;

  let program p =
    let operator (op : operator) =
      `Assoc [ "emit", list piece op.emit; "nonzero", `Bool op.nonzero ]
    in
    let attribute a =
      `Assoc [ "optional", `Bool a.optional; "writable", `Bool a.writable ]
    in
    `Assoc
      [ "scalar", string p.scalar
      ; "max_length", `Int p.max_length
      ; "minimum", number p.minimum
      ; "maximum", number p.maximum
      ; "operators", table operator p.operators
      ; "attributes", table attribute p.attributes
      ; "parameter", list piece p.parameter
      ; "parameter_sep", string p.parameter_sep
      ; "local", list piece p.local
      ; "assign", list piece p.assign
      ; "return_value", list piece p.return_value
      ; "exits", table string p.exits
      ; "call", list piece p.call
      ; "call_sep", string p.call_sep
      ; "statement_sep", string p.statement_sep
      ]
  ;;

  let program_fields = function
    | None -> []
    | Some p -> [ "program", program p ]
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

  let form scope (f : form) =
    [ "name", string f.name
    ; "id", string (form_id scope f)
    ; "identity", option string f.identity
    ; ( "cardinality"
      , string
          (match f.cardinality with
           | Optional -> "optional"
           | Many -> "many") )
    ; "args", list arg f.args
    ; "emit", list piece f.emit
    ; "docs", option doc f.docs
    ; "review", option string f.review
    ; "origins", list origin f.origins
    ]
    @
    match f.assigns with
    | None -> []
    | Some field -> [ "assigns", string field ]
  ;;

  let scope s = s.id, `Assoc [ "forms", list (fun f -> `Assoc (form s f)) s.forms ]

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
     ; "language", string t.language
     ; "version", string t.version
     ; "build", build t.build
     ; "files", table string t.files
     ; "root", string t.root
     ; "scopes", `Assoc (List.map scope t.scopes)
     ; "excluded", list exclusion t.excluded
     ]
     @ program_fields t.program)
;;

module Decode = struct
  open Json

  let items at f v = List.map f (list at v)

  let optional f = function
    | `Null -> None
    | v -> Some (f v)
  ;;

  let text r key = string key (r key)

  let build v =
    let r = record "build" [ "compiler"; "recipe"; "source_url"; "profile" ] v in
    { compiler = text r "compiler"
    ; recipe = int "recipe" (r "recipe")
    ; source_url = optional (string "source_url") (r "source_url")
    ; profile = optional (string "profile") (r "profile")
    }
  ;;

  let origin v =
    let r =
      record ~defaults:[ "column", `Null ] "origin" [ "path"; "line"; "last"; "column" ] v
    in
    { path = text r "path"
    ; line = int "line" (r "line")
    ; last = int "last" (r "last")
    ; column = optional (int "column") (r "column")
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
      | "integer_expr" ->
        ( [ "ranges"; "max_length" ]
        , Integer_expr
            { ranges = items at range (r "ranges"); max_length = int at (r "max_length") }
        )
      | "quoted" ->
        ( [ "allow_backslash"; "nonempty" ]
        , Quoted
            { allow_backslash = bool at (r "allow_backslash")
            ; nonempty = bool at (r "nonempty")
            } )
      | "enum" -> [ "tokens" ], Enum (items at (string at) (r "tokens"))
      | "named_choice" ->
        ( [ "tokens"; "tag"; "prefix"; "max_length" ]
        , Named_choice
            { tokens = items at (string at) (r "tokens")
            ; tag = text r "tag"
            ; prefix = text r "prefix"
            ; max_length = int at (r "max_length")
            } )
      | "parameters" -> [], Parameters
      | "locals" -> [], Locals
      | "commands" ->
        let finish =
          match text r "finish" with
          | "return" -> Return
          | "decision" -> Decision
          | other -> Source.fail "%s has unknown finish %S" at other
        in
        [ "finish" ], Commands finish
      | "word" -> [], Word
      | "escaped" -> [], Escaped
      | "braced" -> [], Braced
      | "lexeme" -> [ "pattern" ], Lexeme (text r "pattern")
      | "identifier" ->
        [ "max_length" ], Identifier { max_length = int at (r "max_length") }
      | "symbol" ->
        ( [ "max_length"; "targets" ]
        , Symbol
            { max_length = int at (r "max_length")
            ; targets = items at (string at) (r "targets")
            } )
      | "ipv4" -> [], Ipv4
      | "ipv6" -> [], Ipv6
      | "ip" -> [], Ip
      | "network" -> [], Network
      | "variant" -> [ "scope" ], Variant (text r "scope")
      | "series" ->
        ( [ "scope"; "separator"; "terminator" ]
        , Series
            { scope = text r "scope"
            ; separator = text r "separator"
            ; terminator = text r "terminator"
            } )
      | "block" -> [ "scope" ], Block (text r "scope")
      | kind -> Source.fail "%s has unknown kind %S" at kind
    in
    let params, kind =
      match List.assoc_opt "alternatives" fields with
      | None -> params, kind
      | Some tokens ->
        ( "alternatives" :: params
        , Or_token { item = kind; tokens = items at (string at) tokens } )
    in
    let params, kind =
      match List.assoc_opt "optional_prefix" fields with
      | None -> params, kind
      | Some prefix ->
        ( "optional_prefix" :: params
        , Optional_arg { prefix = string at prefix; item = kind } )
    in
    exact at ("name" :: "kind" :: params) fields;
    name, kind
  ;;

  let piece id = function
    | `String s -> Literal s
    | `Assoc [ ("arg", arg) ] -> Argument (string id arg)
    | v -> mismatch id "a literal or one argument reference" v
  ;;

  let program v =
    let r =
      record
        "program"
        [ "scalar"
        ; "max_length"
        ; "minimum"
        ; "maximum"
        ; "operators"
        ; "attributes"
        ; "parameter"
        ; "parameter_sep"
        ; "local"
        ; "assign"
        ; "return_value"
        ; "exits"
        ; "call"
        ; "call_sep"
        ; "statement_sep"
        ]
        v
    in
    let template at v = items at (piece at) v in
    let table key parse =
      List.map (fun (name, v) -> name, parse name v) (fields key (r key))
    in
    let operator name v =
      let r = record name [ "emit"; "nonzero" ] v in
      { emit = template name (r "emit"); nonzero = bool name (r "nonzero") }
    in
    let attribute name v =
      let r = record name [ "optional"; "writable" ] v in
      { optional = bool name (r "optional"); writable = bool name (r "writable") }
    in
    let emit key = template key (r key) in
    { scalar = text r "scalar"
    ; max_length = int "max_length" (r "max_length")
    ; minimum = int64 "minimum" (r "minimum")
    ; maximum = int64 "maximum" (r "maximum")
    ; operators = table "operators" operator
    ; attributes = table "attributes" attribute
    ; parameter = emit "parameter"
    ; parameter_sep = text r "parameter_sep"
    ; local = emit "local"
    ; assign = emit "assign"
    ; return_value = emit "return_value"
    ; exits = table "exits" string
    ; call = emit "call"
    ; call_sep = text r "call_sep"
    ; statement_sep = text r "statement_sep"
    }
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
        ~defaults:[ "assigns", `Null ]
        scope
        [ "name"
        ; "assigns"
        ; "id"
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
    let id = text r "id" in
    if id <> scope ^ "." ^ name
    then Source.fail "form %S is inconsistent with %s.%s" id scope name;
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

  let scope (id, obj) =
    let r = record id [ "forms" ] obj in
    { id; forms = items id (form id) (r "forms") }
  ;;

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

  let candidate obj =
    let r =
      record
        ~defaults:[ "program", `Null ]
        "schema"
        [ "format"
        ; "language"
        ; "version"
        ; "build"
        ; "files"
        ; "root"
        ; "program"
        ; "scopes"
        ; "excluded"
        ]
        obj
    in
    let revision = int "format" (r "format") in
    if revision <> format then Source.fail "unsupported schema format %d" revision;
    let file (path, value) = path, string path value in
    { language = text r "language"
    ; version = text r "version"
    ; build = build (r "build")
    ; files = List.map file (fields "files" (r "files"))
    ; root = text r "root"
    ; program = optional program (r "program")
    ; scopes = List.map scope (fields "scopes" (r "scopes"))
    ; excluded = items "excluded" exclusion (r "excluded")
    }
  ;;
end

let decode obj = Result.bind (Source.protect (fun () -> Decode.candidate obj)) check
