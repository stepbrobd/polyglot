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
        (mode @ [ "path", Escaped ])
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
  let origin, body =
    C_source.section named.C_source.path named.lines "cfg_parse_rpz_policy"
  in
  if
    not
      (List.mem "cname" keys
       && List.exists (String.includes ~affix:{|strcasecmp("cname",|}) body)
  then fail ();
  let tag name kind prefix =
    form ~origins:[ origin ] name [ "value", kind ] [ Literal prefix; Argument "value" ]
  in
  { id = "policy"
  ; forms =
      [ tag "action" (Enum (List.filter (( <> ) "cname") keys)) ""
      ; tag "cname" Escaped "cname "
      ]
  }
;;

let update named syntax =
  let open Lexer in
  let origin = C_source.origin named in
  let branch = origin "parse_updatepolicy" in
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
  let origins = [ branch; origin "parse_matchtype"; origin "parse_matchname" ] in
  let rule mode =
    form
      ~origins
      ~review:"Omit the name with zonesub. Other match types require a name."
      mode
      [ "identity", Escaped
      ; "match", Enum matches
      ; "name", optional ~prefix:" " Escaped
      ; ( "types"
        , optional
            ~prefix:" "
            (Series { scope = "rrtype"; separator = " "; terminator = "" }) )
      ]
      [ Literal (mode ^ " ")
      ; Argument "identity"
      ; Literal " "
      ; Argument "match"
      ; Argument "name"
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
  ; { id = "rrtype"
    ; forms = [ form ~origins "type" [ "value", Fields.bare ] [ Argument "value" ] ]
    }
  ]
;;

let scopes ~named rows =
  let rec visit (codec : Discovery.codec) =
    match codec with
    | Tuple fields | Keyed fields -> List.concat_map (fun (_, c) -> visit c) fields
    | Keyword { item; _ } | List (_, item) -> visit item
    | Other ((("policy tuple" | "update_policy") as name), syntax) -> [ name, syntax ]
    | _ -> []
  in
  let define = function
    | "policy tuple", syntax -> [ policy named syntax ]
    | _, syntax -> update named syntax
  in
  List.concat_map (fun (_, d) -> visit d.Discovery.codec) rows
  |> List.sort_uniq compare
  |> List.concat_map define
;;
