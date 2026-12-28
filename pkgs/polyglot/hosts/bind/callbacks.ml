open Polyglot
open Schema

(* BIND accepts permutations of the keywords in the printed grammar *)
let file syntax =
  let open Lexer in
  let fail () = Source.fail "unknown BIND output syntax %s" syntax in
  let choice token =
    match token.kind with
    | Group ('(', tokens) ->
      (match Option.bind (choices tokens) Fields.alternatives with
       | Some k -> k
       | None -> fail ())
    | Text "<size>" ->
      Or_token { item = Fields.size; tokens = [ "default"; "unlimited" ] }
    | _ -> fail ()
  in
  let key = function
    | { kind = Group ('[', [ { kind = Text name; _ }; item ]); _ } ->
      Fields.keyword name (choice item)
    | _ -> fail ()
  in
  let mode, args =
    match Lexer.read "file" syntax with
    | ({ kind = Group ('(', _); _ } as m) :: rest -> [ "mode", choice m ], rest
    | args -> [], args
  in
  match args with
  | { kind = Text "<quoted_string>"; _ } :: rest ->
    let required =
      List.map
        (fun (name, kind) -> [ name, kind ], [ Literal " "; Argument name ])
        (mode @ [ "path", Matches.quoted ])
    in
    Fields.join (required @ List.map key rest)
  | _ -> fail ()
;;

let words what tokens =
  match Lexer.choices tokens with
  | Some words when List.for_all Schema.word words -> words
  | _ -> Source.fail "unexpected BIND choices in %s" what
;;

let policy named syntax =
  let open Lexer in
  let fail () = Source.fail "unexpected BIND RPZ policy %s" syntax in
  let keys =
    match Lexer.read "rpz" syntax with
    | [ { kind = Group ('(', tokens); _ } ] ->
      (match List.rev tokens with
       | { kind = Text "<quoted_string>"; _ } :: rest -> words syntax (List.rev rest)
       | _ -> fail ())
    | _ -> fail ()
  in
  (* only cname consumes the trailing string in the printed grammar *)
  if not (List.mem "cname" keys) then fail ();
  let origin =
    C_source.require
      named
      "cfg_parse_rpz_policy"
      [ {|if (strcasecmp("cname", cfg_obj_asstring(obj->value.tuple[0])) != 0) {|}
      ; "cfg_parse_void(pctx, NULL, &obj->value.tuple[1])"
      ; "cfg_parse_obj(pctx, fields[1].type,"
      ]
  in
  let tag name kind prefix =
    form ~origins:[ origin ] name [ "value", kind ] [ Literal prefix; Argument "value" ]
  in
  { id = "policy"
  ; forms =
      [ tag "action" (Enum (List.filter (( <> ) "cname") keys)) ""
      ; tag "cname" Matches.astring "cname "
      ]
  }
;;

let update named syntax =
  let open Lexer in
  let require = C_source.require named in
  let branch =
    require
      "parse_updatepolicy"
      [ "return cfg_parse_bracketed_list("
      ; {|strcasecmp(TOKEN_STRING(pctx), "local") == 0|}
      ]
  in
  let modes, matches =
    match Lexer.read "update policy" syntax with
    | [ { kind =
            Group
              ( '('
              , [ { kind = Text "local"; _ }
                ; { kind = Text "|"; _ }
                ; { kind =
                      Group
                        ( '{'
                        , [ { kind = Group ('(', modes); _ }
                          ; { kind = Text "<string>"; _ }
                          ; { kind = Group ('(', matches); _ }
                          ; { kind = Group ('[', [ { kind = Text "<string>"; _ } ]); _ }
                          ; { kind = Text "<rrtypelist>"; _ }
                          ; { kind = End []; _ }
                          ; { kind = Text "..."; _ }
                          ] )
                  ; _
                  }
                ] )
        ; _
        }
      ] -> words syntax modes, words syntax matches
    | _ -> Source.fail "unexpected BIND update policy %s" syntax
  in
  let origins =
    [ branch
    ; require
        "parse_matchtype"
        [ {|strcasecmp(TOKEN_STRING(pctx), "zonesub") == 0|}
        ; "pctx->flags |= CFG_PCTX_SKIP;"
        ]
    ; require
        "parse_matchname"
        [ "if ((pctx->flags & CFG_PCTX_SKIP) != 0) {"
        ; "cfg_parse_void("
        ; "cfg_parse_astring("
        ]
    ]
  in
  if not (List.mem "zonesub" matches) then Source.fail "missing BIND zonesub match";
  let target name =
    if name = "zonesub"
    then form ~origins name [] [ Literal name ]
    else
      form
        ~origins
        name
        [ "value", Matches.astring ]
        [ Literal (name ^ " "); Argument "value" ]
  in
  let rule mode =
    form
      ~origins
      mode
      [ "identity", Matches.astring
      ; "match", Variant "target"
      ; ( "types"
        , optional
            ~prefix:" "
            (Series { scope = "rrtype"; separator = " "; terminator = "" }) )
      ]
      [ Literal (mode ^ " ")
      ; Argument "identity"
      ; Literal " "
      ; Argument "match"
      ; Argument "types"
      ]
  in
  [ { id = "update"
    ; forms =
        [ form ~origins:[ branch ] "local" [] [ Literal "local" ]
        ; form
            ~origins:[ branch ]
            "rules"
            [ "value", Matches.series "grant" ]
            [ Literal "{ "; Argument "value"; Literal " }" ]
        ]
    }
  ; { id = "grant"; forms = List.map rule modes }
  ; { id = "target"; forms = List.map target matches }
  ; { id = "rrtype"
    ; forms = [ form ~origins "type" [ "value", Matches.astring ] [ Argument "value" ] ]
    }
  ]
;;

let socket ~named ~parser { Fields.id; query; none; address } =
  let file, name =
    if query then named, "parse_querysource" else parser, "parse_sockaddrsub"
  in
  let origin =
    let guards =
      if query
      then [ "if (!has_none) {"; "cfg_create_obj(pctx, &cfg_type_none, &obj)" ]
      else []
    in
    C_source.require file name ("cfg_parse_rawaddr(" :: "cfg_parse_rawport(" :: guards)
  in
  let port, emit = Fields.keyword "port" (Fields.wildcard Fields.port) in
  let endpoint =
    form
      ~origins:[ origin; C_source.origin parser "cfg_parse_rawport" ]
      ~review:"BIND deprecates the optional source port. Use * for the wildcard address."
      "endpoint"
      (("address", address) :: port)
      (Argument "address" :: emit)
  in
  let forms =
    if none
    then [ endpoint; form ~origins:[ origin ] "none" [] [ Literal "none" ] ]
    else [ endpoint ]
  in
  { id; forms }
;;

let scopes ~named ~parser rows =
  let rec visit (codec : Discovery.codec) =
    match codec with
    | Keyed fields ->
      ignore
        (C_source.require
           named
           "cfg_parse_kv_tuple"
           [ "if (obj->value.tuple[fn] == NULL &&"
           ; "strcasecmp(f->name, TOKEN_STRING(pctx)) == 0"
           ; "cfg_parse_obj(pctx, f->type, &obj->value.tuple[fn])"
           ]);
      List.concat_map (fun (_, c) -> visit c) fields
    | Tuple fields -> List.concat_map (fun (_, c) -> visit c) fields
    | Keyword { item; _ } | List (_, item) -> visit item
    | Other (name, syntax) -> [ name, syntax ]
    | _ -> []
  in
  let define = function
    | "policy tuple", syntax -> [ policy named syntax ]
    | "update_policy", syntax -> update named syntax
    | name, syntax ->
      Fields.socket name syntax |> Option.map (socket ~named ~parser) |> Option.to_list
  in
  List.concat_map (fun (_, d) -> visit d.Discovery.codec) rows
  |> List.sort_uniq compare
  |> List.concat_map define
;;

(* check_zoneconf permits more in-view clauses than the zone mask lists *)
let in_view source scopes =
  let file = C_source.read source "lib/isccfg/check.c" in
  let origin, branch =
    C_source.block file "check_zoneconf" "if (ztype == CFG_ZONE_INVIEW) {"
  in
  let stale () = Source.fail "%s: unexpected in-view checks" file.path in
  let lookup line =
    match String.split_on_char '"' (String.trim line) with
    | [ "(void)cfg_map_get(zoptions, "; key; ", &fwd);" ] -> Some key
    | _ -> None
  in
  let keys = List.filter_map lookup branch in
  if
    keys = []
    || List.length keys
       <> List.length (List.filter (fun line -> String.trim line = "maxopts++;") branch)
    || not (List.mem "\t\tif (cfg_map_count(zoptions) > maxopts) {" branch)
  then stale ();
  let forward =
    match List.find_opt (fun s -> s.id = "zone.forward") scopes with
    | Some s -> s.forms
    | None -> stale ()
  in
  let copy key =
    match List.find_opt (fun (f : form) -> f.name = key) forward with
    | Some f -> { f with origins = origin :: f.origins }
    | None -> stale ()
  in
  List.map
    (fun s ->
       if s.id = "zone.in-view"
       then { s with forms = s.forms @ List.map copy keys }
       else s)
    scopes
;;

let sequence scope = Series { scope; separator = " "; terminator = "" }
let tokens = sequence "token"

(* an include may cross either boundary of the caller's block *)
let continuation parser =
  let origin, body =
    C_source.section parser.C_source.path parser.lines "cfg_parser_create"
  in
  let special line =
    match String.split_on_char '\'' (String.trim line) with
    | [ "specials["; c; "] = 1;" ] -> Some c
    | _ -> None
  in
  if
    List.filter_map special body |> List.sort compare <> [ "!"; "\""; "/"; ";"; "{"; "}" ]
  then Source.fail "%s: unexpected BIND token delimiters" parser.path;
  let make = form ~origins:[ origin ] in
  let scalar name kind = make name [ "value", kind ] [ Argument "value" ] in
  [ { id = "statement"; forms = [ scalar "line" tokens ] }
  ; { id = "opening"
    ; forms =
        [ make
            "open"
            [ "keyword", Word
            ; "args", optional ~prefix:" " tokens
            ; "before", optional ~prefix:" " (Matches.series "statement")
            ]
            [ Argument "keyword"; Argument "args"; Literal " {"; Argument "before" ]
        ]
    }
  ; { id = "closure"
    ; forms =
        [ make
            "close"
            [ "before", optional ~suffix:" " (Matches.series "statement")
            ; "after", optional ~prefix:" " tokens
            ]
            [ Argument "before"; Literal "}"; Argument "after" ]
        ]
    }
  ; { id = "token"
    ; forms =
        [ scalar "word" Fields.bare
        ; scalar "text" Matches.quoted
        ; form
            ~origins:[ C_source.origin parser "parse_btext" ]
            ~review:"One plugin argument. BIND reads the balanced payload as text."
            "braced"
            [ "value", Braced ]
            [ Argument "value" ]
        ; make "slash" [] [ Literal "/" ]
        ; make "negate" [] [ Literal "!" ]
        ; make
            "block"
            [ "value", Matches.series "statement" ]
            [ Literal "{ "; Argument "value"; Literal " }" ]
        ]
    }
  ]
;;

let maps source ~parser scopes =
  let origin, branch =
    C_source.block
      parser
      "cfg_parse_mapbody"
      {|if (strcasecmp(TOKEN_STRING(pctx), "include") == 0) {|}
  in
  let body = String.concat "\n" branch in
  if
    not
      (List.for_all
         (fun affix -> String.includes ~affix body)
         [ "&cfg_type_qstring"; "parse_semicolon("; "glob(" ])
  then Source.fail "%s: unexpected include syntax" parser.path;
  let include_file =
    form
      ~origins:[ origin ]
      ~cardinality:Many
      ~review:
        "BIND reads each file at this point. Earlier directory settings affect relative \
         paths."
      "include"
      [ "value", Matches.quoted ]
      [ Literal "include "; Argument "value"; Literal ";" ]
  in
  let resume =
    form
      ~origins:[ origin ]
      ~cardinality:Many
      ~review:
        "Open blocks before the include if the file continues them. Tail ends one \
         statement after the include. Close blocks from the inside out. BIND checks the \
         combined clauses."
      "continue"
      [ "open", optional ~suffix:" " (sequence "opening")
      ; "file", Matches.quoted
      ; "tail", optional ~prefix:" " ~suffix:";" tokens
      ; "close", optional ~prefix:" " (Matches.series "closure")
      ]
      [ Argument "open"
      ; Literal "include "
      ; Argument "file"
      ; Literal ";"
      ; Argument "tail"
      ; Argument "close"
      ]
  in
  let add s = { s with forms = s.forms @ [ include_file; resume ] } in
  List.map add (in_view source scopes)
;;
