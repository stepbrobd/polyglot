open Polyglot
open Polyglot_bison

(* qualified keywords map to underscores in the upstream enum names *)
let alternatives build lhs ~symbol =
  let read ((rule : Grammar.rule), active) =
    if (not active) || rule.lhs <> lhs || rule.rhs = [ "net_type_base" ]
    then None
    else (
      let action = "$$ = " ^ symbol rule.rhs ^ ";" in
      Build.check build rule ~action;
      let words = List.map (fun k -> fst (Build.keyword build k)) rule.rhs in
      Some (String.concat "-" words, rule.rhs, rule.origin))
  in
  List.filter_map read build.Build.rules
;;

let network tokens =
  let token = function
    | "IPV4" -> "IP4"
    | "IPV6" -> "IP6"
    | other -> other
  in
  "NET_" ^ String.concat "_" (List.map token tokens)
;;

let tables build =
  let symbol = network in
  let base = Build.plain build "net_type" "net_type_base" in
  let base_types =
    List.map
      (fun (name, tokens, origin) -> name, tokens, [ origin; base ])
      (alternatives build "net_type_base" ~symbol)
  in
  base_types
  @ List.map
      (fun (name, tokens, origin) -> name, tokens, [ origin ])
      (alternatives build "net_type" ~symbol)
;;

let require_lookup start prefix =
  if not (String.starts_with ~prefix:(Build.compact prefix) (Build.code start))
  then Source.fail "unknown channel lookup in %s" (Grammar.describe start)
;;

let common build (start : Grammar.rule) =
  let lookup =
    "$$ = this_channel = channel_config_get(NULL, net_label[$1], $1, this_proto);"
  in
  Build.check build start;
  match start.rhs with
  | [ "net_type_base" ] ->
    require_lookup start lookup;
    alternatives build "net_type_base" ~symbol:network
    |> List.map (fun (_, tokens, at) -> network tokens, tokens, [ start.origin; at ])
  | [ "net_type"; "ospf_af_mc" ] ->
    require_lookup start (lookup ^ "OSPF_CFG->af_mc = $2;");
    let mode shape ~action = Build.rule build "ospf_af_mc" shape ~action in
    let unicast = mode "" ~action:"$$ = 0;" in
    let multicast = mode "MULTICAST" ~action:"$$ = 1;" in
    tables build
    |> List.concat_map (fun (_, tokens, origins) ->
      let bit = network tokens in
      [ bit, tokens, start.origin :: unicast :: origins
      ; bit, tokens @ [ "MULTICAST" ], start.origin :: multicast :: origins
      ])
  | _ -> []
;;

let bgp_profiles source =
  let path = "proto/bgp/bgp.h" in
  let text = Source.read source path |> Polyglot_c.active in
  let limit = Evidence.limit path text in
  let flow, flow_at = limit "BGP_SAFI_FLOW" in
  let family = Re.Perl.compile_pat {|^#define\s+(\w+)\s+BGP_AF\(\s*\w+,\s*(\w+)\s*\)$|} in
  let definitions =
    Registration.lines source path
    |> List.filter_map (fun (n, depth, line) ->
      if depth <> 1
      then None
      else
        Option.map
          (fun m -> Re.Group.get m 1, (Re.Group.get m 2, Schema.origin path n))
          (Re.exec_opt family line))
  in
  let packets = "proto/bgp/packets.c" in
  let table =
    Evidence.excerpt source packets "static const struct bgp_af_desc bgp_af_table[] = {"
  in
  let rows =
    Registration.lines source packets
    |> List.drop table.line
    |> List.take_while (fun (_, _, line) -> line <> "};")
  in
  if List.exists (fun (_, depth, line) -> depth <> 0 || String.contains line '#') rows
  then Source.fail "conditional BGP channel descriptor in %s" packets;
  let rec descriptors entries = function
    | [] -> entries
    | (_, _, "") :: rest -> descriptors entries rest
    | (_, _, "{") :: rest ->
      let fields = List.take_while (fun (_, _, line) -> line <> "},") rest in
      let values =
        List.filter_map
          (fun (n, _, line) ->
             let code = Build.compact line in
             if
               List.exists
                 (fun affix -> String.includes ~affix code)
                 [ ".afi"; ".net"; ".no_igp" ]
             then Some (code, n)
             else None)
          fields
      in
      (match values, List.drop (List.length fields) rest with
       | (afi, line) :: fields, _ :: rest ->
         descriptors ((afi, (line, fields)) :: entries) rest
       | _ -> Source.fail "invalid BGP channel descriptor in %s" packets)
    | _ -> Source.fail "unknown BGP channel table in %s" packets
  in
  let entries = descriptors [] rows in
  let mapping =
    [ Evidence.fragment path text "#define BGP_AF(A, B) (((u32)(A) << 16) | (u32)(B))"
    ; Evidence.fragment path text "#define BGP_SAFI(A) ((u32)(A) & 0xFFFF)"
    ; flow_at
    ; table
    ; Evidence.excerpt
        source
        packets
        {|bgp_get_af_desc(u32 afi)
{
  uint i;
  for (i = 0; i < ARRAY_SIZE(bgp_af_table); i++)
    if (bgp_af_table[i].afi == afi)
      return &bgp_af_table[i];|}
    ]
  in
  fun afi bit ->
    let code, at =
      List.filter_map
        (fun (key, entry) -> if key = afi then Some entry else None)
        definitions
      |> Build.unique afi
    in
    let safi, value = limit code in
    let stale () = Source.fail "unknown BGP channel capabilities for %s" afi in
    if safi > 0xffff then stale ();
    let field = ".afi=" ^ afi ^ "," in
    let line, fields =
      List.filter_map
        (fun (key, entry) -> if key = field then Some entry else None)
        entries
      |> Build.unique afi
    in
    let scope, last =
      let net = ".net=" ^ bit ^ "," in
      match safi = flow, fields with
      | true, [ (target, _); (".no_igp=1,", last) ] when target = net -> "bgp.flow", last
      | false, [ (target, last) ] when target = net -> "bgp.channel", last
      | _ -> stale ()
    in
    let row = Schema.origin packets line ~last in
    scope, row :: at :: value :: mapping
;;

let bgp_body id =
  Schema.([ "value", Block id ], [ Literal "{\n"; Argument "value"; Literal "\n};" ])
;;

let channels source build allowed =
  let start = Build.find build "bgp_channel_start" "bgp_afi" in
  require_lookup
    start
    "const struct bgp_af_desc *desc = bgp_get_af_desc($1); if (!desc) cf_error();\n\
    \     this_channel = channel_config_get(&channel_bgp, desc->name, desc->net, \
     this_proto);";
  let symbol tokens =
    let token = function
      | "MULTICAST" -> "MC"
      | other -> other
    in
    "BGP_AF_" ^ String.concat "_" (List.map token tokens)
  in
  let profile = bgp_profiles source in
  let lookup (name, tokens, rule) =
    let bit = network [ List.hd tokens ] in
    let scope, at = profile (symbol tokens) bit in
    Option.map (fun origins -> name, tokens, rule, scope, at @ origins) (allowed bit)
  in
  List.filter_map lookup (alternatives build "bgp_afi" ~symbol)
;;

let table_reference source build =
  let ref_rule = Build.find build "rtable" "CF_SYM_KNOWN" in
  let masters =
    let check = Evidence.excerpt source "nest/rt-table.c" in
    match ref_rule.action with
    | Some "cf_assert_symbol($1, SYM_TABLE); $$ = $1->table;" ->
      check
        {|rt_new_table(cf_get_symbol(c, "master4"), NET_IP4);
rt_new_table(cf_get_symbol(c, "master6"), NET_IP6);|}
    | Some
        {|cf_assert_symbol($1, SYM_TABLE);
  if (!$1->table) rt_new_default_table($1);
  $$ = $1->table;|}
      ->
      check
        {|c->def_tables[NET_IP4] = cf_implicit_symbol(c, "master4", SYM_TABLE, table, NULL);
c->def_tables[NET_IP6] = cf_implicit_symbol(c, "master6", SYM_TABLE, table, NULL);|}
    | _ -> Source.fail "unreviewed table lookup in %s" (Grammar.describe ref_rule)
  in
  [ ref_rule.origin; masters ]
;;

let channel_table build =
  [ Build.rule
      build
      "channel_item_"
      "TABLE rtable"
      ~action:
        {|if (this_channel->net_type && ($2->addr_type != this_channel->net_type))
       cf_error("Incompatible table type");
     this_channel->table = $2;|}
  ; Build.plain build "channel_item" "channel_item_"
  ]
;;
