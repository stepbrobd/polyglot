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

let channels source build =
  let symbol tokens =
    let token = function
      | "MULTICAST" -> "MC"
      | other -> other
    in
    "BGP_AF_" ^ String.concat "_" (List.map token tokens)
  in
  let lookup (name, tokens, rule) =
    let network =
      match List.hd tokens with
      | "IPV4" -> "IP4"
      | "IPV6" -> "IP6"
      | token -> token
    in
    let row = Printf.sprintf ".afi = %s,\n.net = NET_%s," (symbol tokens) network in
    name, tokens, rule, Evidence.excerpt source "proto/bgp/packets.c" row
  in
  List.map lookup (alternatives build "bgp_afi" ~symbol)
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
  ; Build.plain build "bgp_channel_item" "channel_item"
  ]
;;
