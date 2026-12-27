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

let parse lines = Grammar.read ("%%\n#line 1 \"proto/bgp/config.Y\"\n" ^ lines ^ "\n%%")

let fixture ?original ?(keywords = "") lines =
  let source = Option.value ~default:lines original in
  { Build.rules = List.map (fun r -> r, true) (parse lines)
  ; sources = [ "proto/bgp/config.Y", Array.of_list (String.split_on_char '\n' source) ]
  ; keywords = Build.keywords keywords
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
  Report.
    { version = "3.8.2"
    ; filename = Build.grammar_path
    ; start = "config"
    ; productions
    ; terminals = []
    ; nonterminals = []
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
  rejects [ "cf-parse.xml"; "bgp_proto" ] (fun () -> Build.join (build "OSPF") grammar);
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
  rejects [ "cf-parse.xml"; "unused" ] (fun () -> Build.join duplicate reordered);
  let static = report (root @ [ "conf_entries", [ "STATIC" ] ]) in
  rejects [ "BGP"; "unavailable" ] (fun () ->
    Build.join
      static
      (parse "config: conf_entries END | CLI_MARKER cli_cmd;\nconf_entries: STATIC;"))
;;

let wait first second =
  Printf.sprintf
    "bgp_proto: bgp_proto ERROR WAIT TIME expr ',' expr ';' { \
     BGP_CFG->error_delay_time_min = $%d; BGP_CFG->error_delay_time_max = $%d; };"
    first
    second
;;

let assignment () =
  let valid = wait 5 7 in
  let swapped = wait 7 5 in
  ignore (Recipe.error_wait_time (fixture valid));
  List.iter
    (fun build ->
       rejects [ "bgp_proto"; "$5"; "$7" ] (fun () -> Recipe.error_wait_time build))
    [ fixture ~original:swapped valid; fixture swapped; fixture ~original:valid swapped ];
  rejects [ "ambiguous"; "bgp_proto" ] (fun () ->
    Recipe.error_wait_time (fixture (valid ^ "\n" ^ valid)))
;;

let hold () =
  let build lower =
    Printf.sprintf
      {|bgp_proto: bgp_proto HOLD TIME expr ';' { BGP_CFG->hold_time = $4; if (($4 && $4<%d) || ($4>65535)) cf_error("Hold time must be in range 3-65535 or zero"); };|}
      lower
    |> fixture
  in
  let _, kind = Recipe.hold_time (build 3) in
  let intervals =
    match kind with
    | Schema.Integer ranges -> ranges
    | _ -> Alcotest.fail "expected ranges"
  in
  let allowed n = List.exists (fun (lo, hi) -> lo <= n && n <= hi) intervals in
  Alcotest.(check (list bool))
    "boundaries"
    [ true; false; false; true; true; false ]
    (List.map allowed [ 0L; 1L; 2L; 3L; 65535L; 65536L ]);
  rejects [ "stale"; "HOLD TIME" ] (fun () -> Recipe.hold_time (build 2))
;;

let keywords () =
  let same_line = fixture "symbol: CF_SYM_UNDEFINED | CF_SYM_KNOWN | KEYWORD ;" in
  let first = Build.rule same_line "symbol" "CF_SYM_UNDEFINED" in
  let selected = Schema.form ~origins:[ first ] "symbol" [] [ Literal "x" ] in
  let root = Schema.{ id = "root"; view = Ordered; forms = [ selected ] } in
  (match Recipe.exclusions same_line [ root ] with
   | [ entry ] ->
     Alcotest.(check int) "two other alternatives on the same line" 2 entry.count
   | _ -> Alcotest.fail "missing alternatives");
  let build = fixture ~keywords:{|{ "on", ON },|} "bfd_opts: '{' INVALID_TOKEN '}';" in
  Alcotest.(check string) "spelling" "on" (fst (Build.keyword build "ON"));
  rejects [ "missing"; "OFF" ] (fun () -> Build.keyword build "OFF");
  match Recipe.exclusions build [] with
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

let () =
  let case name = Alcotest.test_case name `Quick in
  Alcotest.run
    "BIRD"
    [ ( "build"
      , [ case "actions and directives" scanner
        ; case "configured report" configured
        ; case "shared release evidence" evidence
        ; case "keywords and dummy token" keywords
        ] )
    ; "BGP", [ case "slot assignments" assignment; case "hold time boundaries" hold ]
    ]
;;
