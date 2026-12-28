open Polyglot
open Polyglot_bison

type t =
  { keywords : (string * (string * Schema.origin)) list
  ; scanner : Schema.origin
  ; digest : string
  }

let read (build : Build.t) =
  let lines =
    Polyglot_c.active ~keep_literals:true ~path:Build.path build.parser.epilogue
    |> String.split_on_char '\n'
    |> List.filter_mapi (fun n line ->
      match String.trim line with
      | "" -> None
      | s -> Some (build.first + n, s))
  in
  let find key =
    match List.filter (fun (_, s) -> s = key) lines with
    | [ (line, _) ] -> line
    | _ -> Source.fail "expected one OpenNTPD scanner marker %S" key
  in
  let first = find "kw_cmp(const void *k, const void *e)" in
  let table = find "static const struct keywords keywords[] = {" in
  let last = find "pushfile(const char *name)" - 1 in
  let row =
    Re.Perl.compile_pat {|^\{\s*"([a-z][a-z0-9_-]*)",\s*([A-Z][A-Z_0-9]*)\s*\},?$|}
  in
  let rec scan words = function
    | (stop, "};") :: _ -> List.rev words, stop
    | (line, text) :: rest ->
      (match Re.exec_opt row text with
       | Some m ->
         let token = Re.Group.get m 2
         and word = Re.Group.get m 1 in
         if List.exists (fun (t, (w, _)) -> t = token || w >= word) words
         then Source.fail "duplicate token or unordered keyword %s" word;
         scan ((token, (word, Schema.origin Build.path line)) :: words) rest
       | None -> Source.fail "%s:%d: unrecognized OpenNTPD keyword row" Build.path line)
    | [] -> Source.fail "incomplete OpenNTPD keyword table"
  in
  let keywords, stop = scan [] (List.drop_while (fun (n, _) -> n <= table) lines) in
  if not (first < table && table < stop && stop < last)
  then Source.fail "unexpected OpenNTPD scanner layout";
  (* new keywords need no change to the review of the surrounding scanner *)
  let code =
    List.filter_map
      (fun (n, s) ->
         if first <= n && n <= last && (n <= table || n >= stop) then Some s else None)
      lines
    |> String.concat "\n"
  in
  { keywords
  ; scanner = Schema.origin Build.path first ~last
  ; digest = Source.digest code
  }
;;

let keyword t token =
  match List.assoc_opt token t.keywords with
  | Some row -> row
  | None -> Source.fail "missing OpenNTPD spelling for %s" token
;;

(* the XML join checks productions but cannot see a stale declaration *)
let declarations prelude directive =
  let spaces = Re.Perl.compile_pat {|[ \t]+|} in
  let parse line =
    match Re.split spaces (String.trim line) with
    | key :: names when key = directive ->
      (match names with
       | tag :: rest
         when String.starts_with ~prefix:"<" tag && String.ends_with ~suffix:">" tag ->
         List.map (fun k -> k, Some (String.sub tag 1 (String.length tag - 2))) rest
       | _ -> List.map (fun k -> k, None) names)
    | _ -> []
  in
  Polyglot_c.active prelude |> String.split_on_char '\n' |> List.concat_map parse
;;

let check (build : Build.t) t =
  (* the lookup, pushback and token dispatch code differs in byte signedness *)
  if
    not
      (List.mem
         t.digest
         [ "f628506320d20a6cbc7479a0d91ae8a6a5269d8be5a90e4c41cae6554c8e7773"
         ; "320e59f046f306466c2b5a13042e10a11ee53ec49c43482b20e6481cf18c01a5"
         ])
  then
    Source.fail "%s:%d: unexpected OpenNTPD scanner %s" Build.path t.scanner.line t.digest;
  let declared =
    [ "ERROR", None; "NUMBER", Some "v.number"; "STRING", Some "v.string" ]
    @ List.map (fun (name, _) -> name, None) t.keywords
  in
  let expected = [ "$end", None; "error", None; "'\\n'", None ] @ declared in
  let symbols = List.map (fun (s : Report.symbol) -> s.name, s.tag) in
  let typed = List.filter (fun (_, tag) -> Option.is_some tag) in
  let declarations = declarations build.parser.prelude in
  let start =
    match declarations "%start", build.parser.rules with
    | [], r :: _ -> r.lhs = build.report.start
    | [ (name, None) ], _ -> name = build.report.start
    | _ -> false
  in
  if not start then Source.fail "OpenNTPD start symbol disagrees with Bison report";
  let same a b = List.sort compare a = List.sort compare b in
  if
    not
      (same (symbols build.report.terminals) expected
       && same (declarations "%token") declared
       && same (declarations "%type") (typed (symbols build.report.nonterminals)))
  then Source.fail "OpenNTPD lexer, declarations and Bison terminals disagree"
;;

let spell t = function
  | "$@" -> Schema.Fixed ""
  | "'\\n'" -> Fixed "\n"
  (* quoted words cannot be reclassified as keywords or numbers *)
  | "STRING" -> Pattern {|"[a-zA-Z0-9.:/_#%* -]{1,255}"|}
  | "NUMBER" -> Pattern "-?[0-9]{1,18}"
  | name -> Fixed (fst (keyword t name))
;;
