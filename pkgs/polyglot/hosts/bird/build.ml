open Polyglot
open Polyglot_bison

let grammar_path = "obj/conf/cf-parse.y"
let lexer_path = "conf/cf-lex.l"

type t =
  { rules : (Grammar.rule * bool) list
  ; initial_actions : (int * string) list
  ; keywords : (string * string * Schema.origin) list
  ; sources : (string * string array) list
  }

let join (report : Report.t) rules =
  if report.start <> "config" || report.filename <> grammar_path
  then Source.fail "expected a BIRD report for %s starting at config" grammar_path;
  let keep (p : Report.production) =
    p.lhs <> "config" || p.rhs = [ "conf_entries"; "END" ]
  in
  let rules = Grammar.join ~keep report rules in
  if
    not
      (List.exists (fun ((r : Grammar.rule), active) -> active && r.lhs = "config") rules)
  then Source.fail "missing configuration root in %s" grammar_path;
  rules
;;

let lines text = String.split_on_char '\n' text

let has_bgp =
  List.exists (fun ((r : Grammar.rule), active) -> active && r.lhs = "bgp_proto")
;;

let discover dir source =
  let report =
    match Report.read (Filename.concat dir "obj/conf/cf-parse.xml") with
    | Ok value -> value
    | Error err ->
      Source.fail "expected a prepared BIRD build with obj/conf/cf-parse.xml (%s)" err
  in
  let grammar =
    Source.read source grammar_path
    |> Grammar.read ~require_epilogue:true ~filename:grammar_path
  in
  let rules = join report grammar.rules in
  let table = Source.read source Keywords.path |> Keywords.read in
  Keywords.check report.terminals table;
  report, grammar, rules, table
;;

let originals ~required dir source rules =
  let path_pattern = Re.Perl.compile_pat {|^([a-z0-9_]+/)+[a-z0-9_]+\.Y$|} in
  let read path =
    let original = path = "conf/gen_parser.m4" || Re.execp path_pattern path in
    if
      (not required)
      && ((not original) || not (Sys.file_exists (Filename.concat dir path)))
    then None
    else if not original
    then Source.fail "unexpected grammar source in BIRD line directive %S" path
    else Some (path, Array.of_list (lines (Source.read source path)))
  in
  rules
  |> List.map (fun ((r : Grammar.rule), _) -> r.origin.path)
  |> List.sort_uniq String.compare
  |> List.filter_map read
;;

let read dir source =
  let _, grammar, rules, table = discover dir source in
  let sources = originals ~required:true dir source rules in
  { rules
  ; sources
  ; keywords = table.keywords
  ; initial_actions = Grammar.initial_actions grammar.prelude
  }
;;

let unique label = function
  | [ x ] -> x
  | [] -> Source.fail "missing BIRD evidence for %s" label
  | _ -> Source.fail "ambiguous BIRD evidence for %s" label
;;

let keyword build token =
  let rows = List.filter (fun (name, _, _) -> token = name) build.keywords in
  let _, spelling, origin = unique token rows in
  if List.exists (fun (name, word, _) -> name <> token && spelling = word) build.keywords
  then Source.fail "conflicting BIRD keyword %s" spelling;
  spelling, origin
;;

let matches_source sources (rule : Grammar.rule) =
  let { Schema.path; line; last } = rule.origin in
  match List.assoc_opt path sources with
  | Some file when line > 0 && line <= last && last <= Array.length file ->
    let lines = Array.sub file (line - 1) (last - line + 1) in
    rule.lines = String.concat "\n" (Array.to_list lines)
  | _ -> false
;;

(* m4 can emit new productions under a line directive from an unrelated file *)
let production_origin sources (rule : Grammar.rule) =
  if matches_source sources rule then rule.origin else rule.physical
;;

let verify_source sources (rule : Grammar.rule) expectation =
  if not (matches_source sources rule)
  then
    Source.fail
      "%s:%d does not match the assembled %s%s"
      rule.origin.path
      rule.origin.line
      (Grammar.describe rule)
      expectation
;;

let check build ?action selected =
  let expectation =
    match action with
    | None -> ""
    | Some code -> ", expected " ^ code
  in
  verify_source build.sources selected expectation;
  if Option.is_some action && action <> selected.action
  then Source.fail "stale BIRD action for %s%s" (Grammar.describe selected) expectation
;;

let find build ?action lhs shape =
  let rhs = if shape = "" then [] else String.split_on_char ' ' shape in
  let selected =
    build.rules
    |> List.filter_map (fun ((r : Grammar.rule), active) ->
      if active && r.lhs = lhs && r.rhs = rhs then Some r else None)
    |> unique (lhs ^ " -> " ^ shape)
  in
  check build ?action selected;
  selected
;;

let rule build ?action lhs shape = (find build ?action lhs shape).origin

let plain build lhs shape =
  let rule = find build lhs shape in
  if Option.is_some rule.action
  then Source.fail "unexpected BIRD action for %s" (Grammar.describe rule);
  rule.origin
;;
