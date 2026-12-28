open Polyglot
open Polyglot_bison
open Schema

let compact = Re.replace_string (Re.Perl.compile_pat {|\s+|}) ~by:""
let code text = Polyglot_c.active text |> compact
let action (r : Grammar.rule) = Option.fold ~none:"" ~some:code r.action

let stale (r : Grammar.rule) =
  Source.fail
    "%s:%d: unexpected OpenNTPD action for %s"
    Build.path
    r.physical.line
    (Grammar.describe r)
;;

let branches (build : Build.t) lhs =
  (* equal productions keep distinct syntax tags but share a typed spelling *)
  let seen = Hashtbl.create 8 in
  List.filter_map
    (fun ((r : Grammar.rule), active) ->
       if (not active) || r.lhs <> lhs
       then None
       else (
         let actions = r.midrules, r.action in
         match Hashtbl.find_opt seen r.rhs with
         | None ->
           Hashtbl.add seen r.rhs actions;
           Some r
         | Some previous when previous = actions -> None
         | Some _ -> stale r))
    build.rules
;;

let rule build lhs rhs =
  match List.find_opt (fun (r : Grammar.rule) -> r.rhs = rhs) (branches build lhs) with
  | Some r -> r
  | None -> Source.fail "missing OpenNTPD production %s -> %s" lhs (String.concat " " rhs)
;;

let quoted max_length = Quoted { min_length = 1; max_length; forbid = "\\" }
let text = quoted 255

let interval =
  Re.Perl.compile_pat
    {|^if\(\$2<(-?[0-9]+)\|\|\$2>(-?[0-9]+)\)\{yyerror\(\);YYERROR;\}opts\.([a-z]+)=\$2;$|}
;;

let bounds (r : Grammar.rule) =
  match Re.exec_opt interval (action r) with
  | Some m when Re.Group.get m 3 = r.lhs ->
    let read n =
      let s = Re.Group.get m n in
      match Int64.of_string_opt s with
      | Some x when Int64.to_string x = s -> x
      | _ -> stale r
    in
    let lo = read 1
    and hi = read 2 in
    (* correction is signed while weight and stratum are stored in bytes *)
    let min, max =
      if r.lhs = "correction"
      then Int64.of_int32 Int32.min_int, Int64.of_int32 Int32.max_int
      else 0L, 255L
    in
    if lo < min || hi > max || lo > hi then stale r;
    Integer [ lo, hi ]
  | _ -> stale r
;;

let field (r : Grammar.rule) =
  let require expected = if action r <> compact expected then stale r in
  match r.lhs, r.rhs with
  | "trusted", [ token ] ->
    require "opts.trusted = 1;";
    Some (token, None)
  | "refid", [ token; "STRING" ] ->
    require
      "size_t l = strlen($2); if (l < 1 || l > 4) { yyerror(); free($2); YYERROR; } \
       opts.refstr = $2;";
    Some (token, Some (quoted 4))
  | "rtable", [ token; "NUMBER" ] ->
    require
      "#ifdef RT_TABLEID_MAX if ($2 < 0 || $2 > RT_TABLEID_MAX) { yyerror(); YYERROR; } \
       #endif opts.rtable = $2;";
    Some (token, Some (Integer [ 0L, Int64.of_int32 Int32.max_int ]))
  | ("correction" | "stratum" | "weight"), [ token; "NUMBER" ] ->
    Some (token, Some (bounds r))
  | _ -> None
;;

(* project an option only where the enclosing action copies its value *)
let storage (build : Build.t) =
  let opts = Polyglot_c.member ~path:Build.path build.parser.prelude "opts" in
  let header =
    Polyglot_c.member ~path:Build.header (Source.read build.source Build.header)
  in
  fun target key ->
    let declaration field =
      match key with
      | "refstr" -> "char *refstr;"
      | "correction" | "rtable" -> "int " ^ key ^ ";"
      | _ -> field ^ " " ^ key ^ ";"
    in
    [ opts (declaration "int"); header target (declaration "u_int8_t") ]
;;

let options build lexer storage id target dest slot fields =
  let one = id ^ "_opt"
  and opts = id ^ "_opts"
  and many = id ^ "_opts_l" in
  let check ?(midrules = []) lhs rhs expected =
    let r = rule build lhs rhs in
    if List.map code r.midrules <> midrules || action r <> expected then stale r;
    r.physical
  in
  let origins =
    [ check opts [] "opts_default();$$=opts;"
    ; check ~midrules:[ "opts_default();" ] opts [ "$@"; many ] "$$=opts;"
    ; check many [ one ] ""
    ; check many [ many; one ] ""
    ]
  in
  let member (parent : Grammar.rule) =
    let choice (r : Grammar.rule) =
      let key = if r.lhs = "refid" then "refstr" else r.lhs in
      if not (List.mem key fields)
      then None
      else
        Option.map
          (fun (token, kind) ->
             let word, location = Lexer.keyword lexer token in
             let args, emit =
               match kind with
               | None -> [], [ Literal word ]
               | Some kind ->
                 [ "value", kind ], [ Literal (word ^ " "); Argument "value" ]
             in
             let origins =
               [ r.physical; parent.physical; location; lexer.scanner ]
               @ storage target key
             in
             form ~origins (String.lowercase_ascii token) args emit)
          (field r)
    in
    match parent.rhs, parent.action with
    | [ name ], None -> List.filter_map choice (branches build name)
    | _ -> []
  in
  let forms = List.concat_map member (branches build one) in
  let copy key = Printf.sprintf "%s->%s=$%d.%s;" dest key slot key in
  { id; forms }, origins, List.map copy fields
;;

let project build lexer =
  let lookup = rule build in
  let options = options build lexer (storage build) in
  let server, server_opts, peers =
    options "server" "ntp_peer" "p" 3 [ "weight"; "trusted" ]
  in
  let sensor, sensor_opts, sensors =
    options
      "sensor"
      "ntp_conf_sensor"
      "s"
      3
      [ "weight"; "correction"; "refstr"; "stratum"; "trusted" ]
  in
  let listen, listen_opts, listeners =
    options "listen" "listen_addr" "la" 4 [ "rtable" ]
  in
  let address_rule = (lookup "address" [ "STRING" ]).physical in
  let url = (lookup "url" [ "STRING" ]).physical in
  let urllist = lookup "urllist" [ "urllist"; "address" ] in
  let expect r fragments =
    let body = action r in
    if not (List.for_all (fun affix -> String.includes ~affix body) fragments)
    then stale r
  in
  expect
    urllist
    [ "if(inet_pton(AF_INET,$2->name,&ina)!=1&&inet_pton(AF_INET6,$2->name,&in6a)!=1){"
    ; "YYERROR;"
    ];
  let ip = [ Literal "\""; Argument "value"; Literal "\"" ] in
  let target =
    form
      ~origins:[ urllist.physical; address_rule; lexer.scanner ]
      "address"
      [ "value", address () ]
      ip
  in
  let series scope =
    optional ~prefix:" " (Series { scope; separator = " "; terminator = "" })
  in
  let main ?review ?(checks = []) rhs origins args pieces =
    let r = lookup "main" rhs in
    expect r checks;
    let tokens = List.take_while (fun token -> List.mem_assoc token lexer.keywords) rhs in
    let words, locations = List.split (List.map (Lexer.keyword lexer) tokens) in
    let origins = (r.physical :: origins) @ locations @ [ lexer.scanner ] in
    let prefix = Literal (String.concat " " words ^ " ") in
    form
      ?review
      ?docs:(Manual.lookup build.manual words)
      ~origins
      (String.lowercase_ascii (List.hd rhs))
      args
      (prefix :: pieces)
  in
  let with_opts ?review ?checks rhs origins first options scope =
    main
      ?review
      ?checks
      rhs
      origins
      [ first, text; options, series scope ]
      [ Argument first; Argument options ]
  in
  let peer token =
    with_opts
      ~checks:("p->query_addr4=query_addr4;" :: "p->query_addr6=query_addr6;" :: peers)
      [ token; "address"; "server_opts" ]
      (address_rule :: server_opts)
      "address"
      "options"
      server.id
  in
  let listener =
    with_opts
      ~review:
        "Routing tables require operating system support. The host checks any \
         platform-specific limit."
      ~checks:listeners
      [ "LISTEN"; "ON"; "address"; "listen_opts" ]
      (address_rule :: listen_opts)
      "address"
      "rtables"
      listen.id
  in
  let device =
    with_opts
      ~review:"Sensor support depends on the operating system."
      ~checks:sensors
      [ "SENSOR"; "STRING"; "sensor_opts" ]
      sensor_opts
      "device"
      "options"
      sensor.id
  in
  let query =
    main
      ~review:"Select the source address for subsequent servers of this address family."
      ~checks:
        [ "if(inet_pton(AF_INET,$3,&sin4.sin_addr)==1)memcpy(&query_addr4,&sin4,sizeof(structsockaddr_in));"
        ; "elseif(inet_pton(AF_INET6,$3,&sin6.sin6_addr)==1)memcpy(&query_addr6,&sin6,sizeof(structsockaddr_in6));"
        ; "YYERROR;"
        ]
      [ "QUERY"; "FROM"; "STRING" ]
      []
      [ "value", address () ]
      ip
  in
  let review = "Constraint checks require a build with TLS support." in
  let constraints =
    main
      ~review
      [ "CONSTRAINTS"; "FROM"; "url" ]
      [ url ]
      [ "value", text ]
      [ Argument "value" ]
  in
  let constraint_ =
    let start = lookup "urllist" [ "url" ] in
    with_opts
      ~review
      [ "CONSTRAINT"; "FROM"; "urllist" ]
      [ start.physical; urllist.physical; url ]
      "url"
      "addresses"
      "target"
  in
  let origins rules = List.map (fun (r : Grammar.rule) -> r.physical) rules in
  let syntax name start =
    form
      ~origins:(origins (branches build start) @ [ lexer.scanner ])
      ~review:
        "Supply double-quoted STRING leaves with 1 to 255 bytes from the grammar's ASCII \
         character set. NUMBER accepts 1 to 18 digits with an optional minus sign. \
         OpenNTPD checks argument values."
      name
      [ "value", Syntax start ]
      [ Argument "value" ]
  in
  let lines = Series { scope = "directive"; separator = ""; terminator = "\n" } in
  let roots = [ lookup "grammar" []; lookup "grammar" [ "grammar"; "main"; "'\\n'" ] ] in
  let directives =
    form
      ~origins:(origins roots)
      ~review:
        "Directives retain their order, including repeated options. Each directive ends \
         with a newline."
      "directives"
      [ "value", lines ]
      [ Argument "value" ]
  in
  let choices =
    [ listener; query; peer "SERVERS"; peer "SERVER"; constraints; constraint_; device ]
  in
  [ { id = "root"; forms = [ directives; syntax "file" "grammar" ] }
  ; { id = "directive"; forms = choices @ [ syntax "syntax" "main" ] }
  ; server
  ; sensor
  ; listen
  ; { id = "target"; forms = [ target ] }
  ]
;;
