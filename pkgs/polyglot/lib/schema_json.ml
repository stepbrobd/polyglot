open Schema

let format = 0

module Encode = struct
  let string s = `String s
  let list f xs = `List (List.map f xs)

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
    let range (lo, hi) =
      let number n = `Intlit (Int64.to_string n) in
      `List [ number lo; number hi ]
    in
    let tag, params =
      match kind with
      | Boolean { yes; no } -> "boolean", [ token "yes" yes; token "no" no ]
      | Integer ranges -> "integer", [ "ranges", list range ranges ]
      | Enum tokens -> "enum", [ "tokens", list string tokens ]
      | Word -> "word", []
      | Identifier { max_length } -> "identifier", [ "max_length", `Int max_length ]
      | Ipv4 -> "ipv4", []
      | Block scope -> "block", [ token "scope" scope ]
    in
    `Assoc (token "name" name :: token "kind" tag :: params)
  ;;

  let piece = function
    | Literal s -> string s
    | Argument arg -> `Assoc [ "arg", string arg ]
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
  ;;

  let scope s =
    ( s.id
    , `Assoc
        [ ( "view"
          , string
              (match s.view with
               | Named -> "named"
               | Ordered -> "ordered") )
        ; "forms", list (fun f -> `Assoc (form s f)) s.forms
        ] )
  ;;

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
    [ "format", `Int format
    ; "language", string t.language
    ; "version", string t.version
    ; "build", build t.build
    ; "files", `Assoc (List.map (fun (path, hash) -> path, string hash) t.files)
    ; "root", string t.root
    ; "scopes", `Assoc (List.map scope t.scopes)
    ; "excluded", list exclusion t.excluded
    ]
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
      | "enum" -> [ "tokens" ], Enum (items at (string at) (r "tokens"))
      | "word" -> [], Word
      | "identifier" ->
        [ "max_length" ], Identifier { max_length = int at (r "max_length") }
      | "ipv4" -> [], Ipv4
      | "block" -> [ "scope" ], Block (text r "scope")
      | kind -> Source.fail "%s has unknown kind %S" at kind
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
        scope
        [ "name"; "id"; "cardinality"; "args"; "emit"; "docs"; "review"; "origins" ]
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
    ; args = items id (arg id) (r "args")
    ; emit = items id (piece id) (r "emit")
    ; docs = optional doc (r "docs")
    ; review = optional (string id) (r "review")
    ; origins = items id origin (r "origins")
    }
  ;;

  let scope (id, obj) =
    let r = record id [ "view"; "forms" ] obj in
    let view =
      match text r "view" with
      | "named" -> Named
      | "ordered" -> Ordered
      | v -> Source.fail "%s has unknown view %S" id v
    in
    { id; view; forms = items id (form id) (r "forms") }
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
        "schema"
        [ "format"
        ; "language"
        ; "version"
        ; "build"
        ; "files"
        ; "root"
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
    ; scopes = List.map scope (fields "scopes" (r "scopes"))
    ; excluded = items "excluded" exclusion (r "excluded")
    }
  ;;
end

let decode obj = Result.bind (Source.protect (fun () -> Decode.candidate obj)) check
