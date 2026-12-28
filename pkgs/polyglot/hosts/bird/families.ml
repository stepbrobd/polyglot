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

(* IGP table assignment dispatches on the target family. Each destination
   can be set independently in the same declaration *)
let igp (field : Schema.form) =
  let open Schema in
  if field.name <> "igp-table" then Source.fail "unexpected IGP table keyword";
  List.map
    (fun family ->
       { field with
         name = field.name ^ "-" ^ family
       ; args = [ "value", Symbol [ "root.table-" ^ family ] ]
       ; cardinality = Optional
       })
    [ "ipv4"; "ipv6" ]
;;

let table_profiles build networks =
  let trie = Build.find build "table_opt" "TRIE bool" in
  let allowed =
    Re.Perl.compile_pat
      {|^if\(!net_val_match\(this_table->addr_type,([A-Z0-9_|]+)\)\)cf_error\(,net_label\[this_table->addr_type\]\);this_table->trie_used=\$2;$|}
  in
  let check =
    match Re.exec_opt allowed (Build.code trie) with
    | Some m -> networks (Re.Group.get m 1)
    | None -> Source.fail "unknown table trie condition"
  in
  fun tokens ->
    match check (network tokens) with
    | Some origins -> "table.prefix", trie.origin :: origins
    | None -> "table", [ trie.origin ]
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
  let macro = Registration.macros source path {|BGP_(?:AF|AFI|SAFI)_\w+|} in
  let number key =
    let _, at = macro key in
    let value, line = Evidence.limit path text key in
    if line <> at || value > 0xffff then Source.fail "invalid BGP family code %s" key;
    value, at
  in
  let flow, flow_at = number "BGP_SAFI_FLOW" in
  let family = Re.Perl.compile_pat {|^BGP_AF\(\s*(\w+),\s*(\w+)\s*\)$|} in
  let identifiers = Hashtbl.create 16 in
  let classify key =
    let expr, at = macro key in
    match Re.exec_opt family expr with
    | None -> Source.fail "unknown BGP family %s" key
    | Some m ->
      let afi, a = number (Re.Group.get m 1)
      and safi, b = number (Re.Group.get m 2) in
      if Hashtbl.mem identifiers (afi, safi)
      then Source.fail "duplicate BGP family code for %s" key;
      Hashtbl.add identifiers (afi, safi) ();
      safi = flow, [ at; a; b ]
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
  let field = Re.Perl.compile_pat {|^\.(\w+)=(\w*),$|} in
  let rec descriptors entries = function
    | [] -> entries
    | (_, _, "") :: rest -> descriptors entries rest
    | (line, _, "{") :: rest ->
      let fields = List.take_while (fun (_, _, line) -> line <> "},") rest in
      let read (n, _, line) =
        match Re.exec_opt field (Build.compact line) with
        | Some m -> Some (Re.Group.get m 1, Re.Group.get m 2)
        | None when line = "" -> None
        | None -> Source.fail "unknown BGP channel descriptor in %s:%d" packets n
      in
      let values = List.filter_map read fields in
      let afi = Build.lookup values "afi"
      and net = Build.lookup values "net" in
      let flow, sources = classify afi in
      let scope =
        match
          ( flow
          , List.filter_map (fun (k, v) -> if k = "no_igp" then Some v else None) values )
        with
        | true, [ "1" ] -> "bgp.flow"
        | false, [] -> "bgp.channel"
        | _ -> Source.fail "unknown BGP channel capabilities for %s" afi
      in
      (match List.drop (List.length fields) rest with
       | (last, _, _) :: rest ->
         let entry = net, scope, Schema.origin packets line ~last :: sources in
         descriptors ((afi, entry) :: entries) rest
       | [] -> Source.fail "unterminated BGP channel descriptor in %s" packets)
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
    let net, scope, evidence = Build.lookup entries afi in
    if bit <> net then Source.fail "unknown BGP channel network for %s" afi;
    scope, evidence @ mapping
;;

let bgp_body id =
  Schema.([ "value", Block id ], [ Literal "{\n"; Argument "value"; Literal "\n};" ])
;;

let channels source build allowed =
  let start = Build.find build "bgp_channel_start" "bgp_afi" in
  require_lookup
    start
    {|const struct bgp_af_desc *desc = bgp_get_af_desc($1);
      if (!desc) cf_error();
      this_channel = channel_config_get(&channel_bgp, desc->name, desc->net, this_proto);
      if (!BGP_CC->desc) {
        BGP_CC->c.in_filter = FILTER_UNDEF;
        BGP_CC->c.out_filter = FILTER_UNDEF;
        BGP_CC->c.ra_mode = RA_UNDEF;
        BGP_CC->afi = $1;
        BGP_CC->desc = desc;|};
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

let table_symbols source build (evidence : Evidence.t) =
  let path = "nest/rt-table.c" in
  let code = Source.read source path in
  let check = Evidence.excerpt source path in
  let ref_rule = Build.find build "rtable" "CF_SYM_KNOWN" in
  let masters, except, check_name =
    match ref_rule.action with
    | Some "cf_assert_symbol($1, SYM_TABLE); $$ = $1->table;" ->
      ( check
          {|rt_new_table(cf_get_symbol(c, "master4"), NET_IP4);
rt_new_table(cf_get_symbol(c, "master6"), NET_IP6);|}
      , None
      , check
          {|if ((s->class == SYM_TABLE) &&
      (s->table == new_config->def_tables[addr_type]) &&
      ((addr_type == NET_IP4) || (addr_type == NET_IP6)))
    return s->table;|}
      )
    | Some
        {|cf_assert_symbol($1, SYM_TABLE);
  if (!$1->table) rt_new_default_table($1);
  $$ = $1->table;|}
      ->
      ( check
          {|c->def_tables[NET_IP4] = cf_implicit_symbol(c, "master4", SYM_TABLE, table, NULL);
c->def_tables[NET_IP6] = cf_implicit_symbol(c, "master6", SYM_TABLE, table, NULL);|}
      , Some "KEYWORD"
      , check
          {|rt_new_table(struct symbol *s, uint addr_type)
{
  if (s->table)
    cf_error("Duplicate configuration of table %s", s->name);|}
      )
    | _ -> Source.fail "unreviewed table lookup in %s" (Grammar.describe ref_rule)
  in
  (* the auxiliary table shares the global symbol length limit *)
  let auxiliary =
    if Re.execp (Re.compile (Re.str "roa_aux_table")) (Polyglot_c.active code)
    then
      [ check
          {|uint sza = strlen(c->name), szb = strlen("!aux");
  char *auxname = alloca(sza + szb + 2);
  memcpy(auxname, c->name, sza);
  memcpy(auxname + sza, "!aux", szb);
  auxname[sza+szb] = 0;

  struct symbol *saux = cf_get_symbol(new_config, auxname);|}
      ; check
          {|if (rc->roa_aux_table)
    {
      rc->trie_used = 0;|}
      ]
    else []
  in
  let name tokens =
    let common = [ check_name; Build.plain build "symbol" "KEYWORD" ] in
    match tokens, auxiliary with
    | [ (("ROA4" | "ROA6") as family) ], _ :: _ ->
      let bit = network [ family ] in
      let version = String.sub family 3 1 in
      let setup =
        check
          (Printf.sprintf
             "case %s:\n\
              c->roa_aux_table = rt_new_aux_table(c, NET_IP%s);\n\
              c->roa_aux_table->trie_used = 1;"
             bit
             version)
      in
      ( Schema.identifier
          ?except
          ~max_length:(evidence.max_length - String.length "!aux")
          ()
      , (setup :: auxiliary) @ common )
    | _ -> Schema.identifier ?except (), common
  in
  name, auxiliary, [ ref_rule.origin; masters ]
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
