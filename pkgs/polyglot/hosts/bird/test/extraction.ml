open Polyglot
open Polyglot_bird
open Polyglot_bison

let rejects words f =
  match Source.protect f with
  | Ok _ -> Alcotest.fail "accepted stale evidence"
  | Error message ->
    List.iter
      (fun word ->
         if not (Re.execp (Re.compile (Re.str word)) message)
         then Alcotest.failf "expected %S in %S" word message)
      words
;;

let parse lines =
  (Grammar.read
     ~filename:"fixture.y"
     ("%%\n#line 1 \"proto/bgp/config.Y\"\n" ^ lines ^ "\n%%"))
    .rules
;;

let table rows =
  Keywords.read
    ("static const struct keyword keyword_list[] = {\n" ^ rows ^ "\n{ NULL, -1 } };\n")
;;

let fixture ?original ?(keywords = "") lines =
  let source = Option.value ~default:lines original in
  { Build.rules = List.map (fun r -> r, true) (parse lines)
  ; initial_actions = []
  ; sources = [ "proto/bgp/config.Y", Array.of_list (String.split_on_char '\n' source) ]
  ; constants = (table keywords).constants
  ; keywords = (table keywords).keywords
  ; declarations =
      Polyglot_action.Declarations.read
        ~undefined:[]
        ~load:(fun _ -> None)
        [ "types.h", "typedef unsigned int uint;\n%union { uint i; }" ]
  ; tags = [ "expr", Some "i" ]
  }
;;

let scanner () =
  let rules =
    parse
      {|
x: BEFORE { if (x) { f("}"); } /* } */ } AFTER %prec LOW
   { f('{'); // }
     finish(); }
#line 22
 | /* empty */
 ;
|}
  in
  match rules with
  | [ first; second ] ->
    Alcotest.(check (list string)) "slots" [ "BEFORE"; "$@"; "AFTER" ] first.rhs;
    Alcotest.(check (list string))
      "midrule action"
      [ {|if (x) { f("}"); } /* } */|} ]
      first.midrules;
    Alcotest.(check (option string)) "precedence" (Some "LOW") first.precedence;
    Alcotest.(check (pair int int)) "span" (2, 4) (first.origin.line, first.origin.last);
    Alcotest.(check int) "line directive" 22 second.origin.line;
    Alcotest.(check (list string)) "empty" [] second.rhs;
    rejects [ "unfinished" ] (fun () -> parse "x: X { /* } */")
  | _ -> Alcotest.fail "wrong number of alternatives"
;;

let report rows =
  let productions =
    List.mapi
      (fun number (lhs, rhs) -> Report.{ number; lhs; rhs; precedence = None })
      rows
  in
  let symbols names =
    List.sort_uniq String.compare names
    |> List.map (fun name -> Report.{ name; tag = None; fixity = None })
  in
  let variables = List.map fst rows in
  let tokens =
    List.concat_map snd rows |> List.filter (fun k -> not (List.mem k variables))
  in
  Report.
    { version = "3.8.2"
    ; filename = Build.grammar_path
    ; start = "config"
    ; productions
    ; terminals = symbols tokens
    ; nonterminals = symbols variables
    }
;;

let configured () =
  let grammar =
    parse
      "config: conf_entries END | CLI_MARKER cli_cmd;\n\
       conf_entries: bgp_proto;\n\
       bgp_proto: BGP;"
  in
  let root =
    [ "config", [ "conf_entries"; "END" ]; "config", [ "CLI_MARKER"; "cli_cmd" ] ]
  in
  let build token =
    report (root @ [ "conf_entries", [ "bgp_proto" ]; "bgp_proto", [ token ] ])
  in
  let rules = Build.join (build "BGP") grammar in
  Alcotest.(check (list bool))
    "configuration only"
    [ true; false; true; true ]
    (List.map snd rules);
  let branches =
    parse
      "config: conf_entries END;\n\
       conf_entries: | conf_entries conf;\n\
       conf: VALID | OPEN hidden opts | MAYBE live;\n\
       hidden: ACTION;\n\
       opts: opts START | nested;\n\
       nested: opts | INVALID_TOKEN;\n\
       live: INVALID_TOKEN | OK;"
  in
  let rows = List.map (fun (r : Grammar.rule) -> r.lhs, r.rhs) branches in
  Alcotest.(check (list bool))
    "exclude branches that depend on an unavailable token"
    [ true
    ; true
    ; true
    ; true
    ; false
    ; true
    ; false
    ; false
    ; false
    ; false
    ; false
    ; false
    ; true
    ]
    (List.map snd (Build.join (report rows) branches));
  let concrete = parse "config: conf END; conf: INVALID_TOKEN; INVALID_TOKEN: NUM;" in
  let concrete_report =
    report (List.map (fun (r : Grammar.rule) -> r.lhs, r.rhs) concrete)
  in
  assert (List.for_all snd (Build.join concrete_report concrete));
  let extra =
    fixture "config: conf_entries END | CLI_MARKER cli_cmd | NUM conf_entries END;"
  in
  let more = report (root @ [ "config", [ "NUM"; "conf_entries"; "END" ] ]) in
  let roots = Build.join more (List.map fst extra.rules) in
  Alcotest.(check (list bool))
    "new entry point"
    [ true; false; true ]
    (List.map snd roots);
  rejects [ "unexpected BIRD root"; "NUM" ] (fun () ->
    Language.project { extra with rules = roots } (fun _ -> Schema.Fixed ""));
  rejects [ "Bison report"; "bgp_proto" ] (fun () -> Build.join (build "OSPF") grammar);
  let reordered =
    parse
      "config: conf_entries END | CLI_MARKER cli_cmd;\n\
       unused: OLD;\n\
       conf_entries: bgp_proto;\n\
       bgp_proto: BGP;"
  in
  let moved =
    report
      (root
       @ [ "conf_entries", [ "bgp_proto" ]; "bgp_proto", [ "BGP" ]; "unused", [ "OLD" ] ]
      )
  in
  Alcotest.(check (list bool))
    "unused rule retains its source position"
    [ true; false; false; true; true ]
    (List.map snd (Build.join moved reordered));
  let duplicate =
    report
      (root
       @ [ "conf_entries", [ "bgp_proto" ]
         ; "bgp_proto", [ "BGP" ]
         ; "bgp_proto", [ "BGP" ]
         ])
  in
  rejects [ "Bison report"; "unused" ] (fun () -> Build.join duplicate reordered);
  let static = report (root @ [ "conf_entries", [ "STATIC" ] ]) in
  let static_rules =
    Build.join
      static
      (parse "config: conf_entries END | CLI_MARKER cli_cmd;\nconf_entries: STATIC;")
  in
  Alcotest.(check bool) "BGP" true (Build.has_bgp rules);
  Alcotest.(check bool) "BGP unavailable" false (Build.has_bgp static_rules)
;;

let test_lexer =
  let at = Schema.origin "test" 1 in
  Evidence.
    { lexer =
        Lexer.read
          {|%%
<CLI>(.|\n) { BEGIN(INITIAL); return CLI_MARKER; }
<INITIAL,COMMENT><<EOF>> { if (check_eof()) return END; }
[;] { return yytext[0]; }
%%
|}
    ; word = []
    ; number = at
    ; quoted = [ at ]
    ; text_length = 4095
    ; address = at
    ; ipv6 = []
    ; max_length = 64
    ; bounds = []
    ; device = at
    }
;;

(* peer settings use the rules of any other protocol *)
let peer () =
  let keywords =
    {|{ "new", FIRST },
{ "switch", SECOND },
{ "multihop", HOPS },
{ "bfd", BFD },
{ "error", ERROR },
{ "wait", WAIT },
{ "time", TIME },
{ "on", ON },
{ "off", OFF },|}
  in
  let fields ?(first = 5) ?(keywords = keywords) () =
    let build =
      fixture
        ~keywords
        (Printf.sprintf
           {|bool: ON { $$ = 1; } | OFF { $$ = 0; };
expr: NUM;
prepare: { reset(); };
bgp_proto: bgp_proto_start proto_name '{'
 | bgp_proto FIRST SECOND bool ';' { BGP_CFG->enabled = $4; }
 | bgp_proto HOPS ';' { BGP_CFG->hops = 64; }
 | bgp_proto HOPS expr ';' { BGP_CFG->hops = $3; if ($3 < 1) cf_error("low"); }
 | bgp_proto BFD bool ';' { if ($3) enable(&BGP_CFG->bfd); else BGP_CFG->bfd = NULL; }
 | bgp_proto ERROR WAIT TIME expr ',' expr ';'
   { BGP_CFG->error_delay_time_min = $%d; BGP_CFG->error_delay_time_max = $%d; }
 | bgp_proto SECOND prepare bool ';' { BGP_CFG->second = $4; }
 | bgp_proto FIRST other ';'
 | bgp_proto bool ';'
 ;|}
           first
           (12 - first))
    in
    let read =
      Scalars.operands
        (Source.create "fixture")
        build
        test_lexer
        ~integer:(fun ranges -> Integer ranges, [])
        ~table:(Symbol [ "root.table" ], [])
    in
    Protocols.body
      (Source.create "fixture")
      build
      test_lexer
      ~read
      ~manual:(Manual.parse ~version:"test" "<label id=\"bgp\">\nBGP settings.")
      ~channels:(fun _ _ -> None)
      { words = [ "bgp" ]
      ; id = "bgp"
      ; sequence = "bgp_proto"
      ; network = None
      ; origins = []
      }
  in
  let base = fields () in
  Alcotest.(check (list (pair string (option string))))
    "names and destinations"
    [ "new-switch", Some "enabled"
    ; "multihop-default", Some "hops"
    ; "multihop", Some "hops"
    ; "bfd", Some "bfd"
    ; "error-wait-time", None
    ; "switch", Some "second"
    ]
    (List.map (fun (f : Schema.form) -> f.name, f.assigns) base);
  let find name fields = List.find (fun (f : Schema.form) -> f.name = name) fields in
  let switch = find "new-switch" base in
  assert (switch.emit = [ Literal "new switch "; Argument "value"; Literal ";" ]);
  assert (switch.args = [ "value", Boolean { yes = "on"; no = "off" } ]);
  assert (Option.map (fun d -> d.Schema.relation) switch.docs = Some Enclosing);
  let slots fields = List.map fst (find "error-wait-time" fields).args in
  Alcotest.(check (list string)) "ordered bounds" [ "lower"; "upper" ] (slots base);
  Alcotest.(check (list string))
    "unknown order"
    [ "value"; "value2" ]
    (slots (fields ~first:7 ()));
  rejects [ "ambiguous"; "SECOND" ] (fun () ->
    fields ~keywords:(keywords ^ "\n{ \"other\", SECOND },") ())
;;

let protocols () =
  let keywords =
    {|{ "new", FIRST },
{ "v3", V3 },
{ "item", OTHER },
{ "ipv8", IP8 },
{ "retry", RETRY },|}
  in
  let build =
    fixture
      ~keywords
      {|proto: left '}' | nested;
left: head proto_name '{' | left shared ';';
head: proto_start versions { this_proto = proto_config_new(&proto_new, $1); };
versions: FIRST | FIRST V3;
nested: start proto_name '{' items '}';
start: proto_start OTHER { this_proto = proto_config_new(&proto_item, $1); };
items: | items shared ';';
shared: choice | RETRY expr ',' expr | channel
  | RETRY expr { /* select timer */ SAMPLE->timer = $2; };
choice: shared | RETRY;
channel: channel_start channel_opt_list channel_end;
channel_start: net_type_base { $$ = this_channel = channel_config_get(NULL, net_label[$1], $1, this_proto); };
net_type_base: IP8 { $$ = NET_IP8; };
channel_opt_list: | '{' channel_opts '}';
channel_opts: | channel_opts channel_item ';';
channel_end: ;|}
  in
  let network =
    List.hd (parse {|entry: START { this_proto -> net_type = $2?NET_IP4:NET_IP6; };|})
  in
  let classify bit = Protocols.initial_network network (Some bit) in
  assert (classify "$$ = 1;" = Some "NET_IP4");
  assert (classify "$$ = 0;" = Some "NET_IP6");
  let source = Source.create "fixture" in
  let stale =
    List.hd
      (parse
         "start: proto_start OTHER { this_proto = proto_config_new(&proto_new, $1); };")
  in
  rejects [ "unknown BIRD protocol allocation" ] (fun () ->
    Registration.allocation source "item" stale);
  let headers = Protocols.headers source build in
  Alcotest.(check (list string))
    "header names"
    [ "new"; "newv3"; "item" ]
    (List.map (fun (h : Protocols.t) -> h.id) headers);
  let integer ranges = Schema.Integer ranges, [] in
  let table = Schema.Symbol [ "root.table-ipv8" ], [] in
  let read =
    Scalars.operands (Source.create "fixture") build test_lexer ~integer ~table
  in
  let fields =
    Protocols.body
      (Source.create "fixture")
      build
      test_lexer
      ~read
      ~manual:(Manual.parse ~version:"test" "")
      ~channels:(fun _ _ -> Some [])
  in
  List.iter
    (fun (h : Protocols.t) ->
       match fields h with
       | [ flag; pair; channel; timer ] ->
         assert (timer.name = "retry" && timer.assigns = Some "timer");
         Alcotest.(check string) "channel family" "ipv8" channel.name;
         assert (channel.args = [ "value", Block "channel" ]);
         Alcotest.(check string) "overload" "retry-default" flag.name;
         Alcotest.(check string) "two arguments" "retry-2" pair.name;
         assert (
           pair.emit
           = [ Literal "retry "
             ; Argument "value"
             ; Literal ", "
             ; Argument "value2"
             ; Literal ";"
             ])
       | _ -> Alcotest.fail "expected three retry forms and one channel")
    headers
;;

let channel () =
  let keywords =
    {|{ "new", FIRST },
{ "setting", SECOND },
{ "retry", RETRY },
{ "policy", POLICY },
{ "mode", MODE },
{ "native", NATIVE },
{ "auto", AUTO },
{ "other", OTHER },
{ "on", ON },
{ "off", OFF },|}
  in
  let build =
    fixture
      ~keywords
      {|bool: ON { $$ = 1; } | OFF { $$ = 0; };
common: FIRST SECOND mode | shared;
mode: bool | AUTO | OTHER;
shared: RETRY NATIVE | RETRY expr { if ($2 > 10) cf_error("retry too large"); }
 | MODE AUTO | MODE OTHER | MODE extended | MODE body | POLICY body | SECOND loop
 | RETRY expr OTHER expr { if ($2 > 10) cf_error("first"); if ($4 > 20) cf_error("last"); }
 | common;
extended: AUTO | deeper;
deeper: NATIVE;
loop: FIRST | loop;
body: FIRST expr;|}
  in
  let integer ranges = Schema.Integer_expr ranges, [] in
  let read =
    Scalars.operands
      (Source.create "fixture")
      build
      test_lexer
      ~integer
      ~table:(Schema.Symbol [ "root.table" ], [])
  in
  let manual = Manual.parse ~version:"test" "" in
  let fields = Channels.fields build test_lexer ~read ~manual ~flow:false "common" in
  let open Schema in
  let arg (f : form) = f.name, f.args in
  assert (
    List.map arg fields
    = [ ( "new-setting"
        , [ ( "value"
            , Or_token
                { item = Boolean { yes = "on"; no = "off" }
                ; tokens = [ "auto"; "other" ]
                } )
          ] )
      ; ( "retry"
        , [ "value", Or_token { item = Integer_expr [ 0L, 10L ]; tokens = [ "native" ] } ]
        )
      ; ( "mode"
        , [ ( "value"
            , Or_token { item = Syntax "body"; tokens = [ "auto"; "other"; "native" ] } )
          ] )
      ; "policy", [ "value", Syntax "body" ]
      ; "setting", [ "value", Syntax "loop" ]
      ; ( "retry-other"
        , [ "value", Integer_expr [ 0L, 10L ]; "other", Integer_expr [ 0L, 20L ] ] )
      ]);
  let protected =
    fixture
      ~keywords:
        ({|{ "import", IMPORT },
{ "table", TABLE },
{ "cork", CORK },
{ "threshold", THRESHOLD },
|}
         ^ keywords)
      {|bool: ON { $$ = 1; } | OFF { $$ = 0; };
stale: IMPORT TABLE NATIVE | IMPORT TABLE bool { BGP_CC->export_table = $3; };
changed: CORK THRESHOLD expr bool;|}
  in
  let derive = Channels.fields protected test_lexer ~read ~manual ~flow:false in
  rejects [ "unexpected channel action"; "IMPORT TABLE bool" ] (fun () -> derive "stale");
  rejects [ "unexpected channel operands"; "CORK THRESHOLD" ] (fun () -> derive "changed");
  let changed = { build with sources = [] } in
  rejects [ "does not match"; "common" ] (fun () ->
    Channels.fields changed test_lexer ~read ~manual ~flow:false "common")
;;

let documentation () =
  let manual =
    Manual.parse
      ~version:"test"
      {|<label id="bgp-proto-config">
<tag><label id="bgp-first">new switch <m/switch/</tag>
Enable <cf/new switch/ (e.g. for <rfc id="4271">).
<label id="bgp-channel-config">
<tag><label id="bgp-second">new switch <m/switch/</tag>
Channel <m/scope/.
<label id="channel-opts">
<tag><label id="bgp-second">new switch <m/switch/</tag>
Common scope.|}
  in
  let doc = Manual.bgp manual [ "new"; "switch" ] in
  Alcotest.(check string) "source text" "Enable new switch (e.g. for RFC 4271)." doc.text;
  assert (doc.relation = Direct);
  assert (String.ends_with ~suffix:"#bgp-first" doc.anchor);
  let check bgp line text =
    let entry =
      Option.get
        (Manual.option
           manual
           (if bgp then "bgp_channel_item" else "channel_item")
           "new switch")
    in
    Alcotest.(check string) "channel text" text entry.text;
    assert (entry.origin.line = line && entry.origin.last = line + 1);
    assert (String.ends_with ~suffix:("bird.sgml#L" ^ string_of_int line) entry.anchor)
  in
  check true 5 "Channel scope.";
  check false 8 "Common scope.";
  let duplicate = { manual with labels = manual.labels @ manual.labels } in
  rejects [ "ambiguous"; "new switch" ] (fun () ->
    Manual.bgp duplicate [ "new"; "switch" ])
;;

let capabilities () =
  let named = Functions.filter_symbol in
  assert (named (fixture "filter: symbol_known;") = "symbol_known");
  assert (named (fixture "filter: CF_SYM_KNOWN;") = "CF_SYM_KNOWN");
  rejects [ "ambiguous"; "named filter" ] (fun () ->
    named (fixture "filter: symbol_known | CF_SYM_KNOWN;"));
  let registration = "bgp_register_attrs(void)" in
  let direct = fixture "dynamic_attr: BGP_MED;" in
  let indirect = fixture "lvalue: CF_SYM_KNOWN;" in
  assert (Functions.grammar_med direct "");
  assert (not (Functions.grammar_med indirect registration));
  rejects [ "missing"; "MED" ] (fun () -> Functions.grammar_med indirect "");
  rejects [ "ambiguous"; "MED" ] (fun () -> Functions.grammar_med direct registration)
;;

let keywords () =
  let active =
    table
      {|/*
{ "debug", DEBUG },
*/
{ "debug2", DEBUG },|}
  in
  Alcotest.(check (list (pair string int)))
    "ignore commented keyword rows and retain line numbers"
    [ "debug2", 5 ]
    (List.map (fun (_, word, (at : Schema.origin)) -> word, at.line) active.keywords);
  let direct = "cmd_var: cmd;" in
  let build = fixture ~original:direct (direct ^ "\nextra: HOLD;") in
  let locations =
    List.map (fun (r, _) -> Build.production_origin build.sources r) build.rules
  in
  Alcotest.(check (list (pair string int)))
    "only exact source spans override the assembled location"
    [ "proto/bgp/config.Y", 1; "fixture.y", 4 ]
    (List.map (fun (o : Schema.origin) -> o.path, o.line) locations);
  rejects [ "does not match" ] (fun () -> Build.rule build "extra" "HOLD");
  let stale =
    fixture ~original:"previous:\n   NUM\n | IDENT;" "expr:\n   NUM\n | IDENT;"
  in
  rejects [ "config.Y:1"; "expr -> IDENT" ] (fun () -> Build.rule stale "expr" "IDENT");
  let same_line = fixture "symbol: CF_SYM_UNDEFINED | CF_SYM_KNOWN | KEYWORD ;" in
  let spell = fun name -> Schema.Fixed name in
  let grammar, _ = Language.project same_line spell in
  Alcotest.(check (list string))
    "alternatives on one line"
    [ "CF_SYM_UNDEFINED"; "CF_SYM_KNOWN"; "KEYWORD" ]
    (List.map (fun (p : Schema.production) -> p.tag) (List.assoc "symbol" grammar.rules));
  let build = fixture ~keywords:{|{ "on", ON },|} "bfd_opts: '{' INVALID_TOKEN '}';" in
  Alcotest.(check string) "spelling" "on" (fst (Build.keyword build "ON"));
  rejects [ "missing"; "OFF" ] (fun () -> Build.keyword build "OFF");
  rejects [ "ambiguous"; "NEQ" ] (fun () ->
    Terminals.fixed [ "NEQ", "!="; "NEQ", "<>" ] "NEQ");
  rejects [ "ambiguous"; "threads" ] (fun () ->
    Terminals.fixed [ "THREADS", "threads"; "OSPF", "threads" ] "THREADS");
  let operators = [ "\\"; "\\="; "^"; "[="; "=]" ] in
  let tokens =
    ("NUM", Schema.Pattern "[0-9]+") :: List.map (fun op -> op, Schema.Fixed op) operators
  in
  let pattern =
    match Terminals.fragment { tokens; rules = [] } with
    | Lexeme pattern -> pattern
    | _ -> Alcotest.fail "missing token pattern"
  in
  let matches = Lexical.compile pattern in
  assert (List.for_all matches operators && not (List.exists matches [ "="; "["; "word" ]));
  let dummy = { build with rules = List.map (fun (r, _) -> r, false) build.rules } in
  match snd (Language.project dummy spell) with
  | [ exclusion ] ->
    Alcotest.(check string) "dummy" "dummy rule without a lexer token" exclusion.reason
  | _ -> Alcotest.fail "unclassified dummy rule"
;;

let evidence () =
  let reference = "option\n  guard" in
  let review prefix =
    Evidence.section "lexer" prefix "option" 2 (Source.digest reference)
  in
  let span = review ("more\n" ^ reference) in
  Alcotest.(check (pair int int)) "moved lines" (2, 3) (span.line, span.last);
  rejects [ "missing"; "lexer" ] (fun () -> review "option\n  edited");
  rejects [ "ambiguous"; "lexer" ] (fun () -> review (reference ^ "\n" ^ reference))
;;

let write path text =
  Out_channel.with_open_bin (Filename.concat "fixture" path) (fun ch ->
    output_string ch text)
;;

let copy_hook () =
  let derive line =
    let text = "struct protocol proto_static = {\n  " ^ line ^ "\n};\n" in
    write "proto/static/static.c" text;
    (Registration.read (Source.create "fixture") "static").copy
  in
  assert (derive ".start = start," = None);
  assert (Option.is_some (derive ".copy_config = static_copy_config,"));
  assert (derive "/*\n.copy_config = discarded,\n*/" = None);
  assert (derive ".copy_config = NULL," = None);
  let reject line =
    rejects [ "ambiguous"; "protocol registration" ] (fun () -> derive line)
  in
  reject ".copy_config = pick(),";
  reject ".copy_config = one,\n.copy_config = two,";
  reject "#if 0\n.copy_config = disabled,\n#endif"
;;

let initializer_action () =
  let build = fixture "dynamic_attr: BGP_MED;" in
  let read build = Functions.initialization (Source.create "fixture") build in
  write "conf/confbase.Y" "%start config";
  rejects [ "unreviewed"; "%initial-action" ] (fun () -> read build);
  write "conf/confbase.Y" "%initial-action { other(); }";
  rejects [ "does not match"; "conf/confbase.Y" ] (fun () -> read build);
  rejects [ "unreviewed"; "%initial-action" ] (fun () ->
    read { build with initial_actions = [ 1, "other();" ] })
;;

let alternatives () =
  let duplicated = fixture "expr: NUM | SYMBOL | NUM | NUM %prec LOW;" in
  let project b = fst (Language.project b (fun token -> Schema.Fixed token)) in
  let rules = List.assoc "expr" (project duplicated).rules in
  Alcotest.(check (list string))
    "distinct tags"
    [ "NUM"; "SYMBOL"; "NUM #2"; "NUM %prec LOW" ]
    (List.map (fun (p : Schema.production) -> p.tag) rules);
  let read text =
    let build = fixture text in
    let entries = Discovery.alternatives ~grammar:(project build) build [] in
    Inventory.make ~host:"bird" ~version:"1" ~features:[] entries
  in
  let before = read "setting: HOLD TIME expr;\nexpr: NUM | SYMBOL | NUM;" in
  let after = read "\nsetting: HOLD TIME expr;\nexpr: NUM | '(' expr ')' | NUM;" in
  let field key x = Json.get key (Json.fields key x) key in
  match Inventory.diff before after with
  | Error e -> Alcotest.fail e
  | Ok diff ->
    let names k =
      Json.list k (field k diff) |> List.map (fun x -> Json.string k (field "name" x))
    in
    let check = Alcotest.(check (list string)) in
    check "new child" [ "expr -> '(' expr ')'" ] (names "added");
    check "deleted child" [ "expr -> SYMBOL" ] (names "removed");
    check "parent and duplicate keep their identities" [] (names "changed");
    Alcotest.(check int) "moved lines" 3 (Json.int "relocated" (field "relocated" diff))
;;

let inventory () =
  let header =
    {|static const struct keyword keyword_list[] = {
{ "route", ROUTE },
{ "NET_IP4", -((T_ENUM_NET_TYPE<<16) | NET_IP4) },
{ NULL, -1 } };|}
  in
  write "VERSION" "3.8.4";
  write Keywords.path header;
  write Build.lexer_path "%%";
  let get = function
    | Ok x -> x
    | Error err -> Alcotest.fail err
  in
  let field key x = Json.get key (Json.fields key x) key in
  let list key x = Json.list key (field key x) in
  let read () = Discovery.read ~major:3 "fixture" |> get in
  let partial = read () in
  let production = "conf_entries -> ROUTE $@ END %prec LOW" in
  let second = production ^ " #2" in
  let origins inventory =
    list "entries" (Inventory.encode inventory)
    |> List.filter (fun e ->
      List.mem (field "name" e) [ `String production; `String second ])
    |> List.concat_map (list "origins")
    |> List.map (fun x -> Json.string "path" (field "path" x))
  in
  Alcotest.(check (list string))
    "inventory with assembled grammar only"
    [ Build.grammar_path; Build.grammar_path ]
    (origins partial);
  write
    "proto/static/config.Y"
    (String.make 20 '\n' ^ "conf_entries: ROUTE { a(); } END %prec LOW { finish(); }\n");
  write
    "proto/bgp/config.Y"
    (String.make 3 '\n' ^ "            | ROUTE { b(); } END %prec LOW { close(); }\n");
  let base = read () in
  let value = Inventory.encode base in
  assert (list "features" value = []);
  let entry name =
    list "entries" value |> List.find (fun e -> field "name" e = `String name)
  in
  let facts name = field "facts" (entry name) in
  Alcotest.(check (list string))
    "origins follow action order across files"
    [ "proto/static/config.Y"; "proto/bgp/config.Y" ]
    (origins base);
  assert (field "token" (facts "route") = `String "ROUTE");
  assert (field "type" (facts "NET_IP4") = `String "T_ENUM_NET_TYPE");
  assert (
    field "rhs" (facts production)
    = `List [ `String "ROUTE"; `String "$@"; `String "END" ]);
  assert (field "tag" (facts second) = `String "ROUTE $@ END %prec LOW #2");
  let grammar = Source.read (Source.create "fixture") Build.grammar_path in
  let trimmed = String.trim grammar in
  assert (String.ends_with ~suffix:"%%" trimmed);
  write Build.grammar_path (String.sub trimmed 0 (String.length trimmed - 2));
  rejects [ "missing epilogue delimiter" ] (fun () ->
    Build.discover "fixture" (Source.create "fixture"));
  write Build.grammar_path grammar;
  let replace old by text = Re.replace_string (Re.compile (Re.str old)) ~by text in
  let changed old by =
    write Build.grammar_path (replace old by grammar);
    Inventory.diff base (read ())
    |> get
    |> list "changed"
    |> List.map (fun entry -> field "name" entry |> Json.string "name")
    |> List.sort String.compare
  in
  let check = Alcotest.(check (list string)) in
  check "moved lines" [] (changed "#line 20" "#line 25");
  check
    "alternative order"
    [ "production-order" ]
    (changed "conf_entries END | CLI" "CLI | conf_entries END");
  check "initializer" [ "%initial-action"; "prelude" ] (changed "prepare();" "reset();");
  check "first midrule" [ production ] (changed "a();" "prepare();");
  check "second final action" [ second ] (changed "close();" "finish();");
  write Keywords.path (replace {|{ "route", ROUTE },|} "" header);
  assert (Result.is_error (Discovery.read "fixture"));
  rejects [ "keyword table entry" ] (fun () -> table {|{ "route", filter_name() },|})
;;

let () =
  let case name = Alcotest.test_case name `Quick in
  Alcotest.run
    "BIRD"
    [ ( "build"
      , [ case "actions and directives" scanner
        ; case "configured report" configured
        ; case "protocol variants" protocols
        ; case "protocol copy hook" copy_hook
        ; case "shared release evidence" evidence
        ; case "MED evidence" capabilities
        ; case "filter initialization" initializer_action
        ; case "keywords and dummy token" keywords
        ; case "projected alternatives" alternatives
        ; case "pre-projection inventory" inventory
        ] )
    ; ( "BGP"
      , [ case "peer settings" peer
        ; case "channel alternatives" channel
        ; case "protocol documentation" documentation
        ] )
    ]
;;
