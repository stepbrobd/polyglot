open Polyglot
open Polyglot_bison

let grammar_path = "obj/conf/cf-parse.y"
let lexer_path = "conf/cf-lex.l"

type t =
  { rules : (Grammar.rule * bool) list
  ; initial_actions : (int * string) list
  ; constants : (string * string * string * Schema.origin) list
  ; keywords : (string * string * Schema.origin) list
  ; sources : (string * string array) list
  ; declarations : Polyglot_action.Declarations.t
  }

let join (report : Report.t) rules =
  if report.start <> "config" || report.filename <> grammar_path
  then Source.fail "expected a BIRD report for %s starting at config" grammar_path;
  let token name =
    List.exists (fun (t : Report.symbol) -> t.name = name) report.terminals
  in
  let cli = token "CLI_MARKER"
  and dummy = token "INVALID_TOKEN" in
  let keep (p : Report.production) =
    match p.lhs, p.rhs with
    | "config", "CLI_MARKER" :: _ -> not cli
    | _ -> not (dummy && List.mem "INVALID_TOKEN" p.rhs)
  in
  let rules = Grammar.join ~keep report rules in
  if
    not
      (List.exists (fun ((r : Grammar.rule), active) -> active && r.lhs = "config") rules)
  then Source.fail "missing configuration root in %s" grammar_path;
  rules
;;

let lines text = String.split_on_char '\n' text

let features rules =
  List.filter_map
    (function
      | { Grammar.rhs = "proto_start" :: token :: _; origin; _ }, true ->
        (match String.split_on_char '/' origin.path with
         | [ "proto"; family; "config.Y" ] -> Some family
         | _ -> Some (String.lowercase_ascii token))
      | _ -> None)
    rules
  |> List.sort_uniq String.compare
;;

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
  |> List.concat_map (fun ((r : Grammar.rule), _) ->
    [ (fst r.heading).path; r.origin.path ])
  |> List.sort_uniq String.compare
  |> List.filter_map read
;;

let unique label = function
  | [ x ] -> x
  | [] -> Source.fail "missing BIRD evidence for %s" label
  | _ -> Source.fail "ambiguous BIRD evidence for %s" label
;;

let lookup entries key =
  List.filter_map (fun (name, value) -> if name = key then Some value else None) entries
  |> unique key
;;

(* the lexer, grammar and generated parser must agree on the numeric payloads *)
let check_values source (report : Report.t) prelude =
  let types =
    [ "%token", report.terminals, "NUM", "i"
    ; "%type", report.nonterminals, "expr", "i"
    ; "%type", report.nonterminals, "expr_us", "time"
    ]
  in
  let check path text =
    let member = Polyglot_c.select_member ~path text "%union" in
    let field declaration =
      member declaration (fun s ->
        if String.starts_with ~prefix:"#" s
        then Source.fail "conditional BIRD union in %s" path;
        if s = declaration then Some () else None)
      |> ignore
    in
    field "uint i;";
    field "btime time;";
    let declared = Grammar.declarations text in
    let check (directive, _, name, tag) =
      let kind = lookup (declared directive) name in
      if kind <> Some tag then Source.fail "unexpected BIRD type for %s in %s" name path
    in
    List.iter check types
  in
  let path = "conf/confbase.Y" in
  let header =
    match String.split_first ~sep:"\nCF_GRAMMAR" (Source.read source path) with
    | Some (text, _) -> text
    | None -> Source.fail "missing BIRD declarations in %s" path
  in
  check path header;
  check grammar_path prelude;
  let require (_, symbols, name, tag) =
    if
      not
        (List.exists
           (fun (t : Report.symbol) -> t.name = name && t.tag = Some tag)
           symbols)
    then Source.fail "unexpected BIRD report type for %s" name
  in
  List.iter require types
;;

(* the assembled prologue includes the header behind every parser action *)
let declarations dir source prelude =
  let load path =
    if Sys.file_exists (Filename.concat dir path)
    then Some (Source.read source path)
    else None
  in
  let prologue =
    String.split_first ~sep:"\n%}" prelude |> Option.fold ~none:"" ~some:fst
  in
  let platform = "sysdep/cf/linux.h" in
  let root path = Option.map (fun text -> path, text) (load path) in
  Polyglot_action.Declarations.read
    ~undefined:[ "MACROS_ONLY" ]
    ~load
    (Option.to_list (root platform) @ [ grammar_path, prologue ])
;;

let read dir source =
  let report, grammar, rules, table = discover dir source in
  check_values source report grammar.prelude;
  let sources = originals ~required:true dir source rules in
  { rules
  ; sources
  ; keywords = table.keywords
  ; constants = table.constants
  ; initial_actions = Grammar.initial_actions grammar.prelude
  ; declarations = declarations dir source grammar.prelude
  }
;;

let is_keyword build token = List.exists (fun (t, _, _) -> token = t) build.keywords

let keyword build token =
  let rows = List.filter (fun (name, _, _) -> token = name) build.keywords in
  let _, spelling, origin = unique token rows in
  if List.exists (fun (name, word, _) -> name <> token && spelling = word) build.keywords
  then Source.fail "conflicting BIRD keyword %s" spelling;
  spelling, origin
;;

let mismatch sources (rule : Grammar.rule) =
  let matches ({ Schema.path; line; last } : Schema.origin) text =
    match List.assoc_opt path sources with
    | Some file when line > 0 && line <= last && last <= Array.length file ->
      let lines = Array.sub file (line - 1) (last - line + 1) in
      text = String.concat "\n" (Array.to_list lines)
    | _ -> false
  in
  let heading, text = rule.heading in
  if not (matches heading text)
  then Some heading
  else if not (matches rule.origin rule.lines)
  then Some rule.origin
  else None
;;

(* m4 can emit new productions under a line directive from an unrelated file *)
let production_origin sources (rule : Grammar.rule) =
  match mismatch sources rule with
  | None -> rule.origin
  | Some _ -> rule.physical
;;

let verify_source sources (rule : Grammar.rule) expectation =
  match mismatch sources rule with
  | None -> ()
  | Some at ->
    Source.fail
      "%s:%d does not match the assembled %s%s"
      at.path
      at.line
      (Grammar.describe rule)
      expectation
;;

let compact = Re.replace_string (Re.Perl.compile_pat {|\s+|}) ~by:""

let code (r : Grammar.rule) =
  Option.value ~default:"" r.action |> Polyglot_c.active |> compact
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

let branches build name =
  List.filter_map
    (fun ((r : Grammar.rule), active) -> if active && r.lhs = name then Some r else None)
    build.rules
;;

let below build start =
  let active =
    List.filter_map (fun (r, active) -> if active then Some r else None) build.rules
  in
  let heads =
    List.map (fun (r : Grammar.rule) -> r.lhs) active |> Derivable.Names.of_list
  in
  Derivable.select
    ~start
    ~terminal:(fun k -> not (Derivable.Names.mem k heads))
    (fun (r : Grammar.rule) -> r.lhs, r.rhs)
    active
;;

let checked build rule =
  check build rule;
  rule.Grammar.origin
;;

let find build ?action lhs shape =
  let rhs = if shape = "" then [] else String.split_on_char ' ' shape in
  let selected =
    branches build lhs
    |> List.filter (fun (r : Grammar.rule) -> r.rhs = rhs)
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
