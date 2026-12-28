open Polyglot
open Polyglot_bison

let string s = `String s

(* m4 line markers change when a source declaration moves *)
let normalize text =
  Build.lines text
  |> List.filter (fun line -> not (String.starts_with ~prefix:"#line " line))
  |> String.concat "\n"
;;

let catalog sources =
  Catalog.{ start = "config"; origin = Build.production_origin sources; normalize }
;;

let alternatives ~grammar (build : Build.t) scopes =
  Catalog.alternatives
    (catalog build.sources)
    ~constructor:"root.declarations"
    ~outside:Language.outside
    ~envelope:Language.envelope
    ~grammar
    build.rules
    scopes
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
        [ ( "actions"
          , `List
              (List.map
                 (fun (_, body) -> string (Source.digest (normalize body)))
                 actions) )
        ]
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
      ignore (Build.declarations dir source grammar.prelude);
      let included =
        List.map fst (Source.files source)
        |> List.filter (fun path ->
          List.mem (Filename.extension path) [ ".c"; ".h" ]
          && not (String.starts_with ~prefix:"obj/" path))
      in
      let files =
        [ Instructions.path
        ; Instructions.definitions
        ; Instructions.names
        ; "lib/strtoul.c"
        ; "lib/ip.c"
        ; "sysdep/unix/io.c"
        ; "sysdep/unix/main.c"
        ; "nest/iface.c"
        ; "nest/proto.c"
        ; "nest/rt-table.c"
        ]
        @ (if List.mem "bmp" features then [ "sysdep/unix/alloc.c" ] else [])
        @
        if bgp
        then
          [ "proto/bgp/attrs.c"; "proto/bgp/packets.c" ]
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
      List.sort_uniq String.compare (included @ files @ protocols)
      |> List.map (fun path ->
        if Sys.file_exists (Filename.concat dir path)
        then section "host" path (string (Source.digest (Source.read source path)))
        else
          Inventory.entry ~kind:"source" ~scope:"host" path [ "state", string "missing" ])
    in
    let lexer = Source.read source Build.lexer_path in
    Inventory.make
      ~host:"bird"
      ~version
      ~features
      ([ section "lexer" Build.lexer_path (string (Source.digest lexer)) ]
       @ dependencies
       @ initialization grammar.prelude
       @ Catalog.evidence (catalog sources) report grammar rules
       @ keywords table))
;;
