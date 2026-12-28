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

let actions (r : Grammar.rule) =
  `Assoc
    [ "final", optional digest r.action; "midrule", `List (List.map digest r.midrules) ]
;;

let production sources (a : Grammar.alternative) =
  let r = a.rule in
  let scope = if a.active then "config" else "other" in
  Inventory.entry
    ~origins:[ Build.production_origin sources r ]
    ~kind:"production"
    ~scope
    (Grammar.signature a)
    [ "lhs", string r.lhs
    ; "rhs", `List (List.map string r.rhs)
    ; "tag", string a.tag
    ; "actions", actions r
    ]
;;

let alternatives ~(grammar : Schema.grammar) (build : Build.t) scopes =
  let cited = Hashtbl.create 128 in
  List.iter
    (fun scope ->
       List.iter
         (fun (form : Schema.form) ->
            List.iter
              (fun origin -> Hashtbl.add cited origin (Schema.form_id scope form))
              form.origins)
         scope.Schema.forms)
    scopes;
  Grammar.alternatives build.rules
  |> List.map (fun (a : Grammar.alternative) ->
    let origin = Build.production_origin build.sources a.rule in
    let links = Hashtbl.find_all cited origin in
    let entry = production build.sources a in
    match Language.outside a with
    | Some why -> Inventory.project entry (Outside why)
    | None
      when Language.envelope a
           || List.exists
                (fun (p : Schema.production) -> p.tag = a.tag && p.symbols = a.rule.rhs)
                (Option.value ~default:[] (List.assoc_opt a.rule.lhs grammar.rules)) ->
      Inventory.project
        ~citations:(List.filter (( <> ) "root.declarations") links)
        entry
        (Constructor [ "root.declarations" ])
    | None when links = [] ->
      Inventory.project entry (Gap "No constructor for this production.")
    | None -> Inventory.project entry (Cited links))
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
    let features = Build.features rules in
    let section scope name hash =
      Inventory.entry ~kind:"source" ~scope name [ "sha256", hash ]
    in
    let dependencies =
      let files =
        [ Terminals.methods_path
        ; "filter/f-inst.c"
        ; "lib/strtoul.c"
        ; "lib/ip.c"
        ; "lib/net.h"
        ; "sysdep/cf/linux.h"
        ; "nest/iface.c"
        ; "nest/iface.h"
        ; "nest/proto.c"
        ; "nest/rt-table.c"
        ; "conf/conf.h"
        ]
        @ (if List.exists (fun f -> List.mem f features) [ "rip"; "ospf"; "bmp" ]
           then [ "sysdep/config.h" ]
           else [])
        @ (if List.mem "rip" features then [ "proto/rip/rip.h" ] else [])
        @ (if List.mem "ospf" features then [ "proto/ospf/ospf.h" ] else [])
        @ (if List.mem "bmp" features
           then [ "proto/bmp/bmp.h"; "sysdep/unix/alloc.c" ]
           else [])
        @ (if List.mem "evpn" features then [ "lib/evpn.h" ] else [])
        @ (if List.mem "rpki" features then [ "proto/rpki/rpki.h" ] else [])
        @
        if bgp
        then
          [ "lib/ip.h"; "proto/bgp/attrs.c"; "proto/bgp/bgp.h"; "proto/bgp/packets.c" ]
          @
          if
            List.exists
              (function
                | { Grammar.lhs = "filter"; rhs = [ "CF_SYM_KNOWN" ]; _ }, true -> true
                | _ -> false)
              rules
          then [ "nest/rt-attr.c" ]
          else []
        else []
      in
      let protocols =
        List.map (fun id -> fst (Registration.implementation id)) features
      in
      List.sort_uniq String.compare (files @ protocols)
      |> List.map (fun path ->
        if Sys.file_exists (Filename.concat dir path)
        then section "host" path (string (Source.digest (Source.read source path)))
        else
          Inventory.entry ~kind:"source" ~scope:"host" path [ "state", string "missing" ])
    in
    (* Changing rule order can affect Bison's resolution of reduce/reduce conflicts *)
    let alternatives = Grammar.alternatives rules in
    let order = List.map Grammar.signature alternatives |> String.concat "\n" in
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
       @ List.map (production sources) alternatives
       @ keywords table))
;;
