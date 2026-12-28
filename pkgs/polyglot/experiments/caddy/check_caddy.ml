open Polyglot
open Schema

(* restrict the return expression to a single direct copy of the parsed value *)
let payload =
  Re.Perl.compile_pat
    {|^return [a-zA-Z0-9_.]+\{([a-zA-Z0-9_]+|"[a-zA-Z0-9_]+"): h\.Val\(\)\}, nil$|}
;;

let unary = function
  | [ "h.Next()"
    ; "if !h.NextArg() {\n\treturn nil, h.ArgErr()\n}"
    ; "if h.NextArg() {\n\treturn nil, h.ArgErr()\n}"
    ; result
    ] -> Re.execp payload result
  | _ -> false
;;

let check_handlers =
  Re.Perl.compile_pat
    {|^for _, result := range allResults \{
\tswitch result\.Value\.\(type\) \{
\tcase caddyhttp\.Route, caddyhttp\.Subroute:
\tdefault:
\t\treturn nil, h\.Errf\("[^"\\\n]*", result\.directive, result\.Value\)
\t\}
\}$|}
;;

(* route preserves order by omitting the directive order from buildSubroute *)
let route = function
  | [ "allResults, err := parseSegmentAsConfig(h)"
    ; "if err != nil {\n\treturn nil, err\n}"
    ; test
    ; "return buildSubroute(allResults, h.groupCounter, nil)"
    ] -> Re.execp check_handlers test
  | _ -> false
;;

let commands = Series { scope = "handler"; separator = "\n"; terminator = "" }
let block head = [ Literal (head ^ " {\n"); Argument "value"; Literal "\n}" ]

let project source (name, value) =
  let get =
    Json.record
      name
      [ "callback"; "body"; "handler"; "line"; "last"; "path"; "sha256" ]
      value
  in
  let text k = Json.string k (get k) in
  let path = text "path" in
  let handler = Json.bool name (get "handler") in
  let body = List.map (Json.string name) (Json.list name (get "body")) in
  if Source.digest (Source.read source path) <> text "sha256"
  then Source.fail "Stale callback for %s" name;
  let origin =
    origin ~last:(Json.int name (get "last")) path (Json.int name (get "line"))
  in
  let origins = [ origin ] in
  let evidence =
    Inventory.entry
      ~kind:"directive"
      ~scope:"http"
      ~origins
      name
      [ "wrapped", `Bool handler
      ; "callback", get "callback"
      ; "body", `String (Source.digest (Json.encode (get "body")))
      ]
  in
  let select review kind emit =
    let f = form ~origins ~review name [ "value", kind ] emit in
    Either.Left f, Inventory.project evidence (Constructor [ "handler." ^ name ])
  in
  if handler && unary body
  then
    (* the first token is reserved for a matcher, even when the value begins with a slash *)
    select
      "One literal argument after the wildcard matcher"
      (Lexeme "[a-zA-Z0-9._/@*+-]+")
      [ Literal (name ^ " * "); Argument "value" ]
  else if
    handler
    && name = "route"
    && route body
    && text "callback"
       = "github.com/caddyserver/caddy/v2/caddyconfig/httpcaddyfile.parseRoute"
  then select "Ordered handler block without a matcher" commands (block name)
  else (
    let reason = if handler then "Unrecognized callback" else "Custom directive parser" in
    let gap = { scope = "handler"; name; reason; count = 1; origin } in
    Either.Right gap, Inventory.project evidence (Gap reason))
;;

let derive root =
  let source = Source.create root in
  let version = String.trim (Source.read source "VERSION") in
  let input = Yojson.Safe.from_string (Source.read source "registry.json") in
  let get = Json.record "registry" [ "modules"; "directives" ] input in
  let modules =
    Json.list "modules" (get "modules")
    |> List.map (fun v ->
      Inventory.entry ~kind:"module" ~scope:"caddy" (Json.string "module" v) [])
  in
  let handlers, directives =
    Json.fields "directives" (get "directives") |> List.map (project source) |> List.split
  in
  let forms, excluded = List.partition_map Fun.id handlers in
  let path = "caddyconfig/httpcaddyfile/httptype.go" in
  let setup =
    String.split_on_char '\n' (Source.read source path)
    |> List.find_index (String.starts_with ~prefix:"func (st ServerType) Setup(")
  in
  let line =
    match setup with
    | Some i -> i + 1
    | None -> Source.fail "Missing HTTP setup"
  in
  let site =
    form
      ~origins:[ origin path line ]
      ~review:"One fixed HTTP test site"
      "site"
      [ "value", commands ]
      (block "http://example.test")
  in
  List.iter
    (fun path -> ignore (Source.read source path))
    [ "caddyconfig/httpcaddyfile/directives.go"; "caddyconfig/caddyfile/dispenser.go" ];
  let files = Source.files source in
  let language = "caddyfile" in
  let inventory =
    Inventory.make
      ~files
      ~host:language
      ~version
      ~features:[ "standard" ]
      (modules @ directives @ List.map Inventory.file files)
  in
  let scopes = [ { id = "file"; forms = [ site ] }; { id = "handler"; forms } ] in
  let schema =
    check
      { language
      ; version
      ; compiler = Version.value
      ; url = None
      ; files
      ; root = "file"
      ; identifier = None
      ; grammar = None
      ; program = None
      ; scopes
      ; excluded
      }
  in
  inventory, schema
;;

let () =
  let ok = function
    | Ok x -> x
    | Error msg -> Source.fail "%s" msg
  in
  let run () =
    match Sys.argv with
    | [| _; root; out |] ->
      let inventory, result = derive root in
      let schema = ok result in
      let plan = Polyglot_nix.Plan.make schema |> ok in
      let write (file, content) =
        Out_channel.with_open_bin (Filename.concat out file) (fun oc ->
          output_string oc content)
      in
      write ("inventory.json", Json.encode (Inventory.encode inventory));
      List.iter write (Polyglot_nix.Emit.files plan schema)
    | _ -> Source.fail "Expected prepared source and output directories"
  in
  match Source.protect run with
  | Ok () -> ()
  | Error msg ->
    prerr_endline msg;
    exit 1
;;
