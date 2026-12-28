open Polyglot
open Polyglot_bison

let literal source = function
  | "RPKI_MAX_VERSION" ->
    let path = "proto/rpki/rpki.h" in
    let alias =
      Re.Perl.compile_pat {|^#define\s+RPKI_MAX_VERSION\s+(RPKI_VERSION_\d+)\s*$|}
    in
    let name, source_line =
      Source.read source path
      |> Polyglot_c.active
      |> Build.lines
      |> List.filter_mapi (fun n line ->
        Option.map
          (fun m -> Re.Group.get m 1, Schema.origin path (n + 1))
          (Re.exec_opt alias line))
      |> Build.unique "RPKI_MAX_VERSION"
    in
    let upper, at = Evidence.bound source path name in
    Int64.of_int upper, [ source_line; at ]
  | value when String.starts_with ~prefix:"(1<<" value ->
    let bits = String.sub value 4 (String.length value - 5) |> int_of_string in
    Int64.shift_left 1L bits, []
  | value -> Int64.of_string value, []
;;

(* Only unconditional single-slot comparisons with cf_error restrict a value.
   A conjunction or a condition on another argument needs a different model. *)
let guard = Re.Perl.compile_pat {|^if\(([\$0-9A-Z_()=<>|]+)\)cf_error\([^;]*\)$|}

let check_u16 source =
  Evidence.prelude
    source
    ~path:"conf/confbase.Y"
    ~name:"check_u16"
    {|check_u16(uint val)
{
  if (val > 0xFFFF)
    cf_error( , val);
}|}
  |> fst
;;

let comparison =
  Re.Perl.compile_pat
    {|^\$(\d+)([<>]=?)(0|[1-9][0-9]{0,9}|RPKI_MAX_VERSION|\(1<<(?:[0-9]|[12][0-9]|30)\))$|}
;;

(* Ignore blocks unless the entire block is a single error call. A guard
   inside a different conditional need not hold for every configuration. *)
let straight_line code =
  let blocks = Re.Perl.compile_pat {|\{(cf_error\([^;{}]*\);)\}|} in
  let action = Re.replace blocks ~f:(fun m -> Re.Group.get m 1) (Build.compact code) in
  if
    String.exists
      (function
        | '{' | '}' | '#' -> true
        | _ -> false)
      action
    || Re.execp (Re.Perl.compile_pat {|\b(break|continue|goto|return)\b|}) code
  then ""
  else action
;;

let restrict ?complete source slot action =
  let lower = 0L
  and upper = 4294967295L in
  let comparison condition =
    let condition =
      if
        String.starts_with ~prefix:"(" condition && String.ends_with ~suffix:")" condition
      then String.sub condition 1 (String.length condition - 2)
      else condition
    in
    Re.exec_opt comparison condition
  in
  let bound (lo, hi, origins) m =
    if Re.Group.get m 1 = slot
    then (
      let n, at = literal source (Re.Group.get m 3) in
      match Re.Group.get m 2 with
      | "<" -> max lo n, hi, at @ origins
      | "<=" -> max lo (Int64.succ n), hi, at @ origins
      | ">" -> lo, min hi n, at @ origins
      | _ -> lo, min hi (Int64.pred n), at @ origins)
    else lo, hi, origins
  in
  let unknown acc =
    match complete with
    | None -> acc
    | Some rule ->
      let context =
        if String.starts_with ~prefix:"new_config->" (Build.code rule)
        then "global"
        else "channel"
      in
      Source.fail "unrecognized %s bound in %s" context (Grammar.describe rule)
  in
  let test ((lo, hi, origins) as acc) statement =
    if statement = ""
    then acc
    else if statement = "check_u16($" ^ slot ^ ")"
    then lo, min hi 65535L, check_u16 source :: origins
    else (
      match Re.exec_opt guard statement with
      | None -> unknown acc
      | Some m ->
        let terms =
          Re.split (Re.compile (Re.str "||")) (Re.Group.get m 1) |> List.map comparison
        in
        (* an unrecognized term can change the truth value of the whole condition *)
        let known = function
          | None -> false
          | Some m -> Option.is_none complete || Re.Group.get m 1 = slot
        in
        if List.for_all known terms
        then List.fold_left bound acc (List.map Option.get terms)
        else unknown acc)
  in
  let lo, hi, origins =
    List.fold_left test (lower, upper, []) (String.split_on_char ';' action)
  in
  [ lo, hi ], origins
;;

(* Storage can be narrower than the expression accepted by the parser. *)
let storage source (rule : Grammar.rule) family declaration =
  let header = "proto/" ^ family ^ "/" ^ family ^ ".h" in
  let config = family ^ "_config" in
  [ Evidence.member source header config declaration
  ; Evidence.excerpt
      source
      rule.origin.path
      (Printf.sprintf
         "#define %s_CFG ((struct %s *) this_proto)"
         (String.uppercase_ascii family)
         config)
  ]
;;

(* only unqualified integer fields, including comma-separated declarations *)
let capacity source ~path ~structure field =
  let declaration =
    Re.Perl.compile_pat {|^(int|uint|u8|u16|u32|btime) (\w+(?:, *\w+)*);$|}
  in
  let select line =
    if String.starts_with ~prefix:"#" line
    then Source.fail "conditional integer declaration in %s struct %s" path structure;
    Option.bind (Re.exec_opt declaration line) (fun m ->
      let names = String.split_on_char ',' (Re.Group.get m 2) |> List.map String.trim in
      if List.mem field names then Some (Re.Group.get m 1) else None)
  in
  let kind, at =
    Polyglot_c.select_member
      ~path
      (Source.read source path)
      ("struct " ^ structure)
      field
      select
  in
  let unsigned n typedef =
    n, [ at; Registration.typedef source "sysdep/config.h" typedef ]
  in
  match kind with
  | "int" -> 2147483647L, [ at ]
  | "uint" -> unsigned 4294967295L "typedef unsigned int uint;"
  | "u8" -> unsigned 255L "typedef uint8_t u8;"
  | "u16" -> unsigned 65535L "typedef uint16_t u16;"
  | "u32" -> unsigned 4294967295L "typedef uint32_t u32;"
  | "btime" -> Int64.max_int, at :: Registration.btime source
  | _ -> Source.fail "unknown BIRD integer storage %s" kind
;;

let integer source (rule : Grammar.rule) slot =
  let code = Option.value ~default:"" rule.action |> Polyglot_c.active in
  let check expected =
    if Build.compact code <> expected
    then Source.fail "stale field assignment for %s" (Grammar.describe rule)
  in
  let byte origins =
    ( [ 0L, 255L ]
    , Registration.typedef source "sysdep/config.h" "typedef uint8_t u8;" :: origins )
  in
  let bounded target ~fits storage =
    let rest =
      match String.split_first ~sep:";" (straight_line code) with
      | Some (assign, rest) when assign = Printf.sprintf "%s=$%d" target slot -> rest
      | _ -> Source.fail "stale channel assignment in %s" (Grammar.describe rule)
    in
    let ranges, at = restrict ~complete:rule source (string_of_int slot) rest in
    if not (List.for_all fits ranges)
    then Source.fail "unrecognized channel bound in %s" (Grammar.describe rule);
    ranges, at @ storage
  in
  let channel declaration typename =
    [ Evidence.member source "proto/bgp/bgp.h" "bgp_channel_config" declaration
    ; Evidence.excerpt
        source
        rule.origin.path
        "#define BGP_CC ((struct bgp_channel_config *) this_channel)"
    ; Registration.typedef source "sysdep/config.h" typename
    ]
  in
  match rule.lhs, rule.rhs with
  | "channel_item_", [ "PREFERENCE"; "expr" ] ->
    let member name = Evidence.member source "nest/protocol.h" name "u16 preference;" in
    let copy = Evidence.excerpt source "nest/proto.c" in
    bounded
      "this_channel->preference"
      ~fits:(fun (_, hi) -> hi <= 65535L)
      [ member "channel_config"
      ; member "channel"
      ; Registration.typedef source "sysdep/config.h" "typedef uint16_t u16;"
      ; copy
          "c->preference = cf->preference;\n\
           c->debug = cf->debug;\n\
           c->merge_limit = cf->merge_limit;"
      ; copy "c->merge_limit = cf->merge_limit;\nc->preference = cf->preference;"
      ]
  | "bgp_channel_item", [ "COST"; "expr" ] ->
    bounded
      "BGP_CC->cost"
      ~fits:(fun (lo, _) -> lo >= 1L)
      (channel "u32 cost;" "typedef uint32_t u32;")
  | ( "bgp_channel_item"
    , ( [ "LONG"; "LIVED"; "STALE"; "TIME"; "expr" ]
      | ("MIN" | "MAX") :: [ "LONG"; "LIVED"; "STALE"; "TIME"; "expr" ] ) ) ->
    let field =
      match rule.rhs with
      | "MIN" :: _ -> "min_llgr_time"
      | "MAX" :: _ -> "max_llgr_time"
      | _ -> "llgr_time"
    in
    bounded
      ("BGP_CC->" ^ field)
      ~fits:(fun (_, hi) -> hi < 16777216L)
      (channel ("uint " ^ field ^ ";") "typedef unsigned int uint;")
  | "evpn_proto_item", [ "VNI"; "expr" ] ->
    check "EVPN_CFG->vni=$2;";
    let limit, origin = Evidence.bound source "lib/evpn.h" "EVPN_VNI_MAX" in
    [ 0L, Int64.of_int limit ], [ origin ]
  | "rip_proto_item", [ "INFINITY"; "expr" ] ->
    check "RIP_CFG->infinity=$2;";
    byte (storage source rule "rip" "u8 infinity;")
  | "rip_proto_item", [ "ECMP"; "bool"; "LIMIT"; "expr" ] ->
    check "RIP_CFG->ecmp=$2?$4:0;";
    byte (storage source rule "rip" "u8 ecmp;")
  | "ospf_proto_item", [ "ECMP"; "bool"; "LIMIT"; "expr" ] ->
    check "OSPF_CFG->ecmp=$2?$4:0;";
    let copy = Evidence.excerpt source "proto/ospf/ospf.c" in
    byte
      (Evidence.member source "proto/ospf/ospf.h" "ospf_proto" "u8 ecmp;"
       :: copy "p->ecmp = c->ecmp;"
       :: copy "p->ecmp = new->ecmp;"
       :: storage source rule "ospf" "uint ecmp;")
  | "bmp_proto", [ "bmp_proto"; "TX"; "BUFFER"; "LIMIT"; "expr"; "';'" ] ->
    check "BMP_CFG->tx_pending_limit=$5*(u64)(1<<20)/page_size;if($5<1)cf_error();";
    (* A MiB needs at most 1024 pages on any supported allocator. *)
    let page = Evidence.excerpt source "sysdep/unix/alloc.c" in
    ( [ 1L, Int64.shift_right_logical 4294967295L 10 ]
    , page
        "if ((u64_popcount(page_size) == 1) && (page_size >= (1 << 10)) && (page_size <= \
         (1 << 18)))"
      :: page "page_size = 4096;"
      :: Registration.typedef source "sysdep/config.h" "typedef unsigned int uint;"
      :: storage source rule "bmp" "uint tx_pending_limit;" )
  | _ -> restrict source (string_of_int slot) (straight_line code)
;;

let description = function
  | "cli", "cli" ->
    Some
      "Use a dedicated socket path. BIRD removes the previous path before opening the \
       listener. Linux allows 107 bytes plus the terminator."
  | "debug_unix", "watchdog-timeout" ->
    Some "BIRD rounds this timeout up to whole seconds. Zero disables it."
  | "bmp_proto", "tx-buffer-limit" ->
    Some
      "MiB. Limit the page count to 32 bits for all supported page sizes, including 1 \
       KiB."
  | "evpn_proto_item", "vni" ->
    Some
      "Limit the identifier to EVPN_VNI_MAX even when the parser accepts larger values."
  | ("ospf_proto_item" | "rip_proto_item"), "ecmp-limit" ->
    Some
      "BIRD stores the limit in an unsigned byte. Zero disables ECMP. With ECMP off the \
       limit is ignored."
  | "rip_proto_item", "infinity" ->
    Some "BIRD stores the metric in an unsigned byte. RIPng reserves 255 for next hops."
  | _ -> None
;;

let text source build (evidence : Evidence.t) (rule : Grammar.rule) =
  let origins = Build.plain build "text" "TEXT" :: evidence.quoted in
  let make ?(min_length = 0) ?(forbid = "") limit extra =
    let max_length = min limit evidence.text_length in
    Schema.Quoted { min_length; max_length; forbid }, origins @ extra
  in
  let code = Build.code rule in
  let check allowed =
    if not (List.mem code allowed)
    then Source.fail "unknown text assignment for %s" (Grammar.describe rule)
  in
  let interface allowed =
    check allowed;
    make
      15
      [ Evidence.member source "nest/iface.h" "iface" "char name[16];"
      ; Evidence.excerpt
          source
          "nest/iface.c"
          "strncpy(i->name, name, sizeof(i->name)-1);"
      ]
  in
  match rule.lhs, rule.rhs with
  | "cli", [ "CLI"; "text"; "cli_opts" ] ->
    check
      [ "this_cli_config->name=$2;cli_config_add_tail(&new_config->cli,this_cli_config);this_cli_config=NULL;"
      ];
    let path = "sysdep/unix/main.c" in
    let call =
      Evidence.uncomment path (Source.read source path)
      |> Build.lines
      |> List.filter_mapi (fun n line ->
        match Build.compact line with
        | "if(sk_open_unix(s,cf->name)<0)"
        | "if(sk_open_unix(s,&main_birdloop,cf->name)<0)" ->
          Some (Schema.origin path (n + 1))
        | _ -> None)
      |> Build.unique "CLI listener"
    in
    make
      ~min_length:1
      107
      [ call
      ; Evidence.excerpt source path "unlink(cf->name);"
      ; Evidence.excerpt
          source
          "sysdep/unix/io.c"
          "ASSERT_DIE(strlen(name) < sizeof(sa.sun_path));"
      ]
  | "bgp_proto", [ "bgp_proto"; "DYNAMIC"; "NAME"; "text"; "';'" ] ->
    make ~forbid:"%" (evidence.max_length - 16) evidence.bounds
  | ( "bmp_proto"
    , [ "bmp_proto"; "SYSTEM"; (("NAME" | "DESCRIPTION") as field); "text"; "';'" ] ) ->
    let target = if field = "NAME" then "sys_name" else "sys_descr" in
    check
      [ "if(!$4||(strlen($4)==0))cf_error();elseif(strlen($4)>MIB_II_STR_LEN)cf_error();BMP_CFG->"
        ^ target
        ^ "=$4;"
      ];
    let limit, at = Evidence.bound source "proto/bmp/bmp.h" "MIB_II_STR_LEN" in
    make ~min_length:1 limit [ at ]
  | "proto_item", [ "VRF"; "text" ] ->
    let assign = "this_proto->vrf=if_get_by_name($2);" in
    interface [ assign; assign ^ "this_proto->vrf_set=1;" ]
  | "kbr_proto_item", [ "BRIDGE"; "DEVICE"; "text" ] ->
    interface [ "KBR_CFG->bridge_dev=if_get_by_name($3);" ]
  | "bgp_proto", [ "bgp_proto"; "INTERFACE"; "text"; "';'" ] ->
    interface [ "BGP_CFG->iface=if_get_by_name($3);" ]
  | _ when String.includes ~affix:"if_get_by_name(" code ->
    Source.fail "unreviewed interface field in %s" (Grammar.describe rule)
  | _ -> make evidence.text_length []
;;
