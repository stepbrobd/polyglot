open Polyglot
open Polyglot_bison
module Int_set = Set.Make (Int)

module Shapes = Map.Make (struct
    type t = string * string list * string option

    let compare = compare
  end)

let grammar_path = "obj/conf/cf-parse.y"
let lexer_path = "conf/cf-lex.l"

type t =
  { rules : (Grammar.rule * bool) list
  ; initial_actions : (int * string) list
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
  (* Bison moves unused productions to the end of the report. Consume one
     matching occurrence per source rule, including midrule action positions *)
  let add index (p : Report.production) =
    let normalize s = if Report.is_action s then "$@" else s in
    let key = p.lhs, List.map normalize p.rhs, p.precedence in
    let active = Int_set.mem p.number reachable in
    Shapes.update key (fun rest -> Some (active :: Option.value ~default:[] rest)) index
  in
  let associate index (rule : Grammar.rule) =
    let key = rule.lhs, rule.rhs, rule.precedence in
    match Shapes.find_opt key index with
    | Some (active :: rest) -> Shapes.add key rest index, (rule, active)
    | _ ->
      Source.fail
        "cf-parse.xml has no match for %s at %s:%d in cf-parse.y"
        (describe rule)
        rule.origin.path
        rule.origin.line
  in
  let index = List.fold_left add Shapes.empty named in
  let _, rules = List.fold_left_map associate index rules in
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
  let grammar = Source.read source grammar_path |> Grammar.read in
  let rules = join report grammar.rules in
  let table = Source.read source Keywords.path |> Keywords.read in
  Keywords.check report.terminals table;
  report, grammar, rules, table
;;

let read dir source =
  let _, grammar, rules, table = discover dir source in
  if not (has_bgp rules) then Source.fail "BGP is unavailable in this BIRD build";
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

let check build ?action selected =
  let expectation =
    match action with
    | None -> ""
    | Some code -> ", expected " ^ code
  in
  verify_source build.sources selected expectation;
  if Option.is_some action && action <> selected.action
  then Source.fail "stale BIRD action for %s%s" (describe selected) expectation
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
  then Source.fail "unexpected BIRD action for %s" (describe rule);
  rule.origin
;;
