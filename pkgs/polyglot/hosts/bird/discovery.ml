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
      let files =
        [ Terminals.methods_path
        ; "filter/f-inst.c"
        ; "lib/strtoul.c"
        ; "lib/ip.c"
        ; "lib/net.h"
        ; "lib/birdlib.h"
        ; "nest/route.h"
        ; "sysdep/cf/linux.h"
        ; "sysdep/unix/io.c"
        ; "sysdep/unix/main.c"
        ; "nest/iface.c"
        ; "nest/iface.h"
        ; "nest/proto.c"
        ; "nest/protocol.h"
        ; "sysdep/config.h"
        ; "nest/rt-table.c"
        ; "conf/conf.h"
        ]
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
