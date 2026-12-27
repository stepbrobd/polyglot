open Polyglot
open Polyglot_bison
module Int_set = Set.Make (Int)

let grammar_path = "obj/conf/cf-parse.y"
let keyword_path = "obj/conf/keywords.h"
let lexer_path = "conf/cf-lex.l"

type t =
  { rules : (Grammar.rule * bool) list
  ; keywords : (string * string * Schema.origin) list
  ; sources : (string * string array) list
  }

let describe (rule : Grammar.rule) =
  Printf.sprintf "%s -> %s" rule.lhs (String.concat " " rule.rhs)
;;

let join (report : Report.t) rules =
  if report.start <> "config" || report.filename <> grammar_path
  then Source.fail "expected a BIRD report for %s starting at config" grammar_path;
  let keep (p : Report.production) =
    p.lhs <> "config" || p.rhs = [ "conf_entries"; "END" ]
  in
  let reachable =
    Report.reachable report ~keep
    |> List.map (fun (p : Report.production) -> p.number)
    |> List.to_seq
    |> Int_set.of_seq
  in
  let named =
    List.filter
      (fun (p : Report.production) -> p.lhs <> "$accept" && not (Report.is_action p.lhs))
      report.productions
  in
  if List.length rules <> List.length named
  then Source.fail "cf-parse.y and cf-parse.xml have different numbers of productions";
  let associate (rule : Grammar.rule) (p : Report.production) =
    let normalize s = if Report.is_action s then "$@" else s in
    if
      rule.lhs <> p.lhs
      || rule.rhs <> List.map normalize p.rhs
      || rule.precedence <> p.precedence
    then
      Source.fail
        "cf-parse.xml rule %d does not match %s in cf-parse.y"
        p.number
        (describe rule);
    rule, Int_set.mem p.number reachable
  in
  let rules = List.map2 associate rules named in
  if
    not
      (List.exists
         (fun ((r : Grammar.rule), active) -> active && r.lhs = "bgp_proto")
         rules)
  then Source.fail "BGP is unavailable in this BIRD build";
  rules
;;

let lines text = String.split_on_char '\n' text

let keywords text =
  let row = Re.Perl.compile_pat {|^\{ "([a-z0-9_]+)", ([A-Z0-9_]+) \},$|} in
  lines text
  |> List.mapi (fun i line ->
    Option.map
      (fun groups ->
         Re.Group.get groups 2, Re.Group.get groups 1, Schema.origin keyword_path (i + 1))
      (Re.exec_opt row line))
  |> List.filter_map Fun.id
;;

let read dir source =
  let report =
    match Report.read (Filename.concat dir "obj/conf/cf-parse.xml") with
    | Ok value -> value
    | Error err ->
      Source.fail "expected a prepared BIRD build with obj/conf/cf-parse.xml (%s)" err
  in
  let rules = Source.read source grammar_path |> Grammar.read |> join report in
  let sources =
    let path_pattern = Re.Perl.compile_pat {|^([a-z0-9_]+/)+[a-z0-9_]+\.Y$|} in
    let read path =
      if path <> "conf/gen_parser.m4" && not (Re.execp path_pattern path)
      then Source.fail "unexpected grammar source in BIRD line directive %S" path;
      path, Array.of_list (lines (Source.read source path))
    in
    rules
    |> List.map (fun ((r : Grammar.rule), _) -> r.origin.path)
    |> List.sort_uniq String.compare
    |> List.map read
  in
  { rules; sources; keywords = keywords (Source.read source keyword_path) }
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

let verify_source sources (rule : Grammar.rule) expectation =
  let { Schema.path; line; last } = rule.origin in
  let matches =
    match List.assoc_opt path sources with
    | Some file when line > 0 && line <= last && last <= Array.length file ->
      let lines = Array.sub file (line - 1) (last - line + 1) in
      rule.lines = String.concat "\n" (Array.to_list lines)
    | _ -> false
  in
  if not matches
  then
    Source.fail
      "%s:%d does not match the assembled %s%s"
      path
      line
      (describe rule)
      expectation
;;

let rule build ?action lhs shape =
  let rhs = if shape = "" then [] else String.split_on_char ' ' shape in
  let selected =
    build.rules
    |> List.filter_map (fun ((r : Grammar.rule), active) ->
      if active && r.lhs = lhs && r.rhs = rhs then Some r else None)
    |> unique (lhs ^ " -> " ^ shape)
  in
  let expectation =
    match action with
    | None -> ""
    | Some code -> ", expected " ^ code
  in
  verify_source build.sources selected expectation;
  if Option.is_some action && action <> selected.action
  then Source.fail "stale BIRD action for %s%s" (describe selected) expectation;
  selected.origin
;;
