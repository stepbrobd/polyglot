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

let series ?(separator = "\n") scope = Series { scope; separator; terminator = "" }
let block head = head @ [ Literal " {\n"; Argument "value"; Literal "\n}" ]

(* the outer parser groups a line with its optional block before calling the directive *)
let segment ~origins ~review name fields head =
  let args = optional ~prefix:" " (series ~separator:" " "token") in
  let body = optional ~prefix:" {\n" ~suffix:"\n}" (series "line") in
  form
    ~origins
    ~review
    name
    (fields @ [ "args", args; "block", body ])
    (head @ [ Argument "args"; Argument "block" ])
;;

(* Caddy expands environment references before tokenization, even inside quotes *)
let token =
  let atom extra =
    "([][a-zA-Z0-9_./:*@?=+,~!%&()^|'" ^ extra ^ "-]|[{][a-zA-Z0-9_.:%?-]+[}])"
  in
  Lexeme (atom "" ^ "+|\"" ^ atom " #<>" ^ "*\"")
;;

let value name kind = [ "value", kind ], [ Literal (name ^ " "); Argument "value" ]

let invoke = function
  | [ "h.Next()"
    ; "if !h.NextArg() {\n\treturn nil, h.ArgErr()\n}"
    ; "for h.Next() || h.NextBlock(0) {\n\treturn nil, h.ArgErr()\n}"
    ; "if h.State[namedRouteKey] == nil {\n\
       \th.State[namedRouteKey] = map[string]struct{}{}\n\
       }"
    ; "h.State[namedRouteKey].(map[string]struct{})[h.Val()] = struct{}{}"
    ; "return &caddyhttp.Invoke{Name: h.Val()}, nil"
    ] -> true
  | _ -> false
;;

let ordered (d : Discovery.entry) =
  d.wrapped
  && d.name = "route"
  && route d.body
  && d.callback = "github.com/caddyserver/caddy/v2/caddyconfig/httpcaddyfile.parseRoute"
;;

let directive ~routes (d : Discovery.entry) =
  if d.wrapped && unary d.body
  then
    Some
      ( "One literal argument after the wildcard matcher."
      , value (d.name ^ " *") (Lexeme "[a-zA-Z0-9._/@*+-]+") )
  else if routes && d.wrapped && invoke d.body
  then
    Some
      ( "Call a named route. Caddy resolves the route name."
      , value (d.name ^ " *") (Symbol [ "root.route" ]) )
  else if ordered d
  then
    Some
      ( "Ordered HTTP directives without a matcher. Caddy checks route eligibility."
      , ([ "value", series "directive" ], block [ Literal d.name ]) )
  else None
;;

let port name =
  let var = name ^ "Port" in
  [ "d.Next()"
  ; "var " ^ var ^ " int"
  ; "var " ^ var ^ "Str string"
  ; "if !d.AllArgs(&" ^ var ^ "Str) {\n\treturn 0, d.ArgErr()\n}"
  ; "var err error"
  ; var ^ ", err = strconv.Atoi(" ^ var ^ "Str)"
  ; "if err != nil {\n\treturn 0, d.Errf(\"converting port '%s' to integer value: %v\", "
    ^ var
    ^ "Str, err)\n}"
  ; "return " ^ var ^ ", nil"
  ]
;;

let argument =
  Re.Perl.compile_pat
    {|^if !d\.Next\(\) \{( //[^\n]*)?\n\treturn nil, d\.ArgErr\(\)\n\}$|}
;;

let option (d : Discovery.entry) =
  let one note kind = Some (note, value d.name kind) in
  match d.body with
  | [ "return true, nil" ] ->
    Some ("Presence enables this option.", ([], [ Literal d.name ]))
  | [ "d.Next()"
    ; "if !d.Next() {\n\treturn \"\", d.ArgErr()\n}"
    ; "val := d.Val()"
    ; "if d.Next() {\n\treturn \"\", d.ArgErr()\n}"
    ; "return val, nil"
    ] -> one "One Caddyfile token." token
  | [ consume
    ; duration
    ; "dur, err := caddy.ParseDuration(d.Val())"
    ; "if err != nil {\n\treturn nil, err\n}"
    ; "return caddy.Duration(dur), nil"
    ]
    when Re.execp argument consume && Re.execp argument duration ->
    one "One duration token. Caddy parses the units." token
  | statements when statements = port "http" || statements = port "https" ->
    one "An integer in the TCP port range." (Integer [ 0L, 65535L ])
  | _ -> None
;;

let project ~scope ?(folds = []) ?segment_origin recognize entries =
  let escape = scope ^ ".directive" in
  let project (d : Discovery.entry) =
    let name = d.name in
    if name = "import" then Source.fail "Caddyfile reserves import for preprocessing";
    let fold = List.assoc_opt name folds in
    let origins = d.origin :: Option.to_list fold in
    let id = scope ^ "." ^ name in
    let selected, gap, links, state =
      match recognize d with
      | Some (review, (args, emit)) ->
        ( form ~origins ~review name args emit
        , None
        , (if Option.is_some segment_origin then [ id; escape ] else [ id ])
        , Inventory.Constructor [ id ] )
      | None ->
        let reason =
          if d.wrapped
          then "Unrecognized handler callback"
          else "Custom " ^ scope ^ " parser"
        in
        let gap =
          { scope; name = name ^ " arguments"; reason; count = 1; origin = d.origin }
        in
        let review = "Caddy checks the ordered argument tokens and optional block." in
        ( segment ~origins ~review name [] [ Literal name ]
        , Some gap
        , [ id ]
        , Inventory.Gap reason )
    in
    let field =
      if d.previous || Option.is_some fold
      then { selected with cardinality = Many }
      else selected
    in
    let cases =
      [ Inventory.project d.registration (Constructor links)
      ; Inventory.project d.parser state
      ]
    in
    field, gap, cases
  in
  let projected = List.map project entries in
  let direct =
    let typed =
      List.filter_map (fun (f, gap, _) -> if gap = None then Some f else None) projected
    in
    match segment_origin, typed with
    | None, _ | _, [] -> []
    | Some origin, forms ->
      let names = List.map (fun (f : form) -> f.name) forms in
      let origins = origin :: List.concat_map (fun (f : form) -> f.origins) forms in
      let review = "Use explicit tokens to supply a matcher to a shorthand directive." in
      [ segment ~origins ~review "directive" [ "name", Enum names ] [ Argument "name" ] ]
  in
  let forms = List.map (fun (f, _, _) -> f) projected @ direct in
  ( forms
  , List.filter_map (fun (_, gap, _) -> gap) projected
  , List.concat_map (fun (_, _, rows) -> rows) projected )
;;

let location source path prefix =
  let match_line line = String.starts_with ~prefix (String.trim line) in
  match
    List.find_index match_line (String.split_on_char '\n' (Source.read source path))
  with
  | Some i -> origin path (i + 1)
  | None -> Source.fail "Missing Caddyfile source for %s in %s" prefix path
;;

(* the outer Go dispatcher can append options even if their callback ignores the
   previous value. require an append and continue in the same gofmt branch *)
let folds source http =
  let branch =
    Re.Perl.compile_pat
      {|\n\t\tif opt == "([a-zA-Z0-9_]+)" \{\n(?:\t\t\t[^\n]*\n)*\t\t\toptions\[opt\] = append\(existingOpts, [a-zA-Z0-9_.]+\)\n\t\t\tcontinue\n\t\t\}|}
  in
  Re.all branch (Source.read source Discovery.http)
  |> List.map (fun m ->
    let name = Re.Group.get m 1 in
    name, http (Printf.sprintf "if opt == %S {" name))
;;

let read dir =
  Source.protect (fun () ->
    let source = Source.create dir in
    let version, directives, options, _ = Discovery.discover source in
    if not (Re.execp (Re.Perl.compile_pat {|^2\.[0-9]+\.[0-9]+$|}) version)
    then Source.fail "Expected a Caddy 2 release, got %S" version;
    if directives = [] || options = [] then Source.fail "Missing Caddy registrations";
    let http = location source Discovery.http in
    let parser = location source Discovery.parser in
    let setup = http "func (st ServerType) Setup(" in
    let globals = http "func (ServerType) evaluateGlobalOptionsBlock(" in
    let global =
      form
        ~origins:[ globals ]
        "global"
        [ "value", Block "global" ]
        [ Literal "{\n"; Argument "value"; Literal "\n}" ]
    in
    let matcher = http "func parseMatcherDefinitions(" in
    let line = parser "func (p *parser) directive()" in
    let reserved = parser {|if value == "import" && p.isNewLine()|} in
    let lexer = location source Discovery.lexer "func (l *lexer) next()" in
    let name = identifier ~except:"reserved" () in
    (* an unwrapped named route can lose every handler after the first when Caddy
       consolidates adjacent handlers and then simplifies the subroute *)
    let routes =
      List.find_opt ordered directives
      |> Option.map (fun (d : Discovery.entry) ->
        form
          ~origins:
            [ parser {|if len(keys) == 1 && strings.HasPrefix(keys[0].Text, "&(")|}
            ; http "func (ServerType) extractNamedRoutes("
            ; d.origin
            ]
          ~identity:"name"
          ~cardinality:Many
          ~review:"An ordered route block. Use invoke to call this named route."
          "route"
          [ "name", identifier (); "value", series "directive" ]
          [ Literal "&("
          ; Argument "name"
          ; Literal ") {\nroute {\n"
          ; Argument "value"
          ; Literal "\n}\n}"
          ])
    in
    let site =
      form
        ~origins:[ setup ]
        ~identity:"name"
        ~cardinality:Many
        ~review:"One site address. Caddy may reorder handlers outside a route."
        "site"
        [ "name", name; "value", series "directive" ]
        (block [ Argument "name" ])
    in
    let named =
      segment
        ~origins:[ matcher ]
        ~review:"Define a named matcher without its leading at sign."
        "matcher"
        [ "name", Lexeme "[][a-zA-Z0-9._/:*+-]+" ]
        [ Literal "@"; Argument "name" ]
    in
    let fields, gaps, rows =
      project
        ~scope:"directive"
        ~segment_origin:line
        (directive ~routes:(Option.is_some routes))
        directives
    in
    let settings, missing, other =
      project ~scope:"global" ~folds:(folds source http) option options
    in
    let sub =
      segment
        ~origins:[ line ]
        ~review:"The enclosing directive determines valid names and arguments."
        "line"
        [ "name", name ]
        [ Argument "name" ]
    in
    let word =
      form
        ~origins:[ lexer ]
        ~review:"One token with simple placeholders. Double-quote text with spaces."
        "token"
        [ "value", token ]
        [ Argument "value" ]
    in
    let scopes =
      [ { id = "root"; forms = (global :: Option.to_list routes) @ [ site ] }
      ; { id = "global"; forms = settings }
      ; { id = "directive"; forms = fields @ [ named ] }
      ; { id = "line"; forms = [ sub ] }
      ; { id = "token"; forms = [ word ] }
      ]
    in
    let grammar =
      { signatures = []
      ; text = None
      ; tokens = [ "IMPORT", Fixed "import" ]
      ; rules =
          [ "reserved", [ { tag = "IMPORT"; symbols = [ "IMPORT" ]; origin = reserved } ]
          ]
      }
    in
    ( { language = Discovery.language
      ; version
      ; compiler = Version.value
      ; url = Some ("https://github.com/caddyserver/caddy/blob/v" ^ version)
      ; files = Source.files source
      ; root = "root"
      ; identifier = Some { pattern = "[][a-zA-Z0-9._/:*@+-]+"; quote = None }
      ; grammar = Some grammar
      ; resolve = None
      ; scopes
      ; excluded = gaps @ missing
      }
    , lazy (rows @ other) ))
;;
