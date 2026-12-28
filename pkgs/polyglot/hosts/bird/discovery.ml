open Polyglot
open Polyglot_bison

let string s = `String s

let optional f = function
  | Some x -> f x
  | None -> `Null
;;

(* m4 line markers change when a source declaration moves *)
let digest text =
  Build.lines text
  |> List.filter (fun line -> not (String.starts_with ~prefix:"#line " line))
  |> String.concat "\n"
  |> Source.digest
  |> string
;;

let signature (r : Grammar.rule) =
  let name = String.trim (Grammar.describe r) in
  match r.precedence with
  | None -> name
  | Some token -> name ^ " %prec " ^ token
;;

let actions (r : Grammar.rule) =
  `Assoc
    [ "final", optional digest r.action; "midrule", `List (List.map digest r.midrules) ]
;;

let productions sources rules =
  let module Groups = Map.Make (struct
      type t = string * string

      let compare = compare
    end)
  in
  (* Keep equal shapes in source order. Synthetic symbol numbers are local
     to an invocation, their positions survive as $@ slots in the RHS. *)
  let add groups (rule, active) =
    let scope = if active then "config" else "other" in
    let key = scope, signature rule in
    Groups.update key (fun old -> Some (rule :: Option.value ~default:[] old)) groups
  in
  let entry ((scope, name), occurrences) =
    let rules = List.rev occurrences in
    let origins = List.map (Build.production_origin sources) rules in
    Inventory.entry
      ~origins
      ~kind:"production"
      ~scope
      name
      [ "count", `Int (List.length rules); "actions", `List (List.map actions rules) ]
  in
  List.fold_left add Groups.empty rules |> Groups.bindings |> List.map entry
;;

let symbol kind (s : Report.symbol) =
  let fixity (level, associativity) =
    let name =
      match associativity with
      | Report.Left -> "left"
      | Right -> "right"
      | Nonassoc -> "nonassoc"
      | Precedence -> "precedence"
    in
    `Assoc [ "level", `Int level; "associativity", string name ]
  in
  Inventory.entry
    ~kind
    ~scope:"parser"
    s.name
    [ "tag", optional string s.tag; "fixity", optional fixity s.fixity ]
;;

let symbols (report : Report.t) =
  let named (s : Report.symbol) = s.name <> "$accept" && not (Report.is_action s.name) in
  List.map (symbol "terminal") report.terminals
  @ List.map (symbol "nonterminal") (List.filter named report.nonterminals)
;;

let keywords (table : Keywords.t) =
  let entry kind (name, origin) =
    Inventory.entry ~origins:[ origin ] ~kind ~scope:"lexer" name
  in
  let word (token, name, origin) =
    entry "keyword" (name, origin) [ "token", string token ]
  in
  let constant (name, tag, value, origin) =
    entry "enum" (name, origin) [ "type", string tag; "value", string value ]
  in
  List.map word table.keywords @ List.map constant table.constants
;;

let initialization prelude =
  match Grammar.initial_actions prelude with
  | [] -> []
  | actions ->
    let origins =
      List.map (fun (line, _) -> Schema.origin Build.grammar_path line) actions
    in
    [ Inventory.entry
        ~origins
        ~kind:"initial-action"
        ~scope:"parser"
        "%initial-action"
        [ "actions", `List (List.map (fun (_, body) -> digest body) actions) ]
    ]
;;

let read ?major dir =
  Source.protect (fun () ->
    let source = Source.create dir in
    let version = Evidence.detect_version ?major source in
    let report, grammar, rules, table = Build.discover dir source in
    let sources = Build.originals ~required:false dir source rules in
    let bgp = Build.has_bgp rules in
    let features = if bgp then [ "bgp" ] else [] in
    let section scope name hash =
      Inventory.entry ~kind:"source" ~scope name [ "sha256", hash ]
    in
    let dependencies =
      let files =
        if bgp
        then
          [ "proto/bgp/attrs.c"
          ; "proto/bgp/bgp.c"
          ; "proto/bgp/bgp.h"
          ; "filter/f-inst.c"
          ; "lib/ip.c"
          ; "lib/ip.h"
          ; "nest/proto.c"
          ; "nest/rt-attr.c"
          ; "nest/rt-table.c"
          ; "proto/bgp/packets.c"
          ; "sysdep/unix/krt.c"
          ; "conf/conf.h"
          ]
        else []
      in
      List.map
        (fun path ->
           section "bgp" path (string (Source.digest (Source.read source path))))
        files
    in
    (* Changing rule order can affect Bison's resolution of reduce/reduce conflicts *)
    let order = List.map (fun (rule, _) -> signature rule) rules |> String.concat "\n" in
    let lexer = Source.read source Build.lexer_path in
    Inventory.make
      ~host:"bird"
      ~version
      ~features
      ([ section "lexer" Build.lexer_path (string (Source.digest lexer))
       ; section "parser" "prelude" (digest grammar.prelude)
       ; section "parser" "epilogue" (digest grammar.epilogue)
       ; section "parser" "production-order" (string (Source.digest order))
       ]
       @ dependencies
       @ initialization grammar.prelude
       @ symbols report
       @ productions sources rules
       @ keywords table))
;;
