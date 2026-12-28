open Polyglot
open Polyglot_bison
module D = Polyglot_action.Declarations
module R = Polyglot_action.Range

let uint = 4294967295L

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

(* parse an action and record the declarations that give it meaning *)
let action source build (rule : Grammar.rule) =
  let declarations = build.Build.declarations in
  let evidence = ref [] in
  let note = function
    | None -> None
    | Some (value, origins) ->
      evidence := origins @ !evidence;
      Some value
  in
  let typedef name = note (D.integer declarations name) in
  let macro name =
    D.macro declarations name |> Option.map (fun (body, at) -> body, [ at ]) |> note
  in
  (* THEAD(kind, list) yields the first element of a typed list *)
  let storage : Polyglot_action.Ast.expr -> R.integer option = function
    | Member (Call (Name "THEAD", Name kind :: _), field) ->
      D.storage declarations (Member (Cast ("struct " ^ kind, Other []), field)) |> note
    | target -> D.storage declarations target |> note
  in
  let accepts = function
    | "check_u16" -> note (Some (Some 65535L, [ check_u16 source ])) |> Option.join
    | _ -> None
  in
  let read apply =
    Option.value ~default:"" rule.action
    |> Polyglot_action.Lexer.parse ~macro ~is_type:(D.is_type declarations)
    |> Fun.flip Option.bind (apply R.{ typedef; storage; accepts; error = "cf_error" })
    |> Option.map (fun value ->
      let origins =
        List.filter (fun (o : Schema.origin) -> o.path <> Build.grammar_path) !evidence
      in
      value, List.sort_uniq compare origins)
  in
  read
;;

(* Values that the action accepts and stores unchanged. None leaves the operand as a
   grammar tree because some effect on it is outside the model. *)
let stored ?(payload = "uint") ?(most = uint) source build rule slot =
  let derive (context : R.context) statements =
    Option.bind (context.typedef payload) (fun operand ->
      R.derive context ~slot ~operand ~universe:(0L, most) statements)
  in
  action source build rule derive
;;

(* whether an action only checks its operands and then sets one field *)
let setting source build rule =
  let open Polyglot_action.Ast in
  let single (_ : R.context) statements =
    let check = function
      | If (_, [ Do (Call (Name "cf_error", _)) ], []) -> true
      | _ -> false
    in
    match List.filter (Fun.negate check) statements with
    | [ Do (Assign (Member _, value)) ] ->
      (match value with
       | Assign _ -> None
       | _ -> Some ())
    | _ -> None
  in
  Option.is_some (action source build rule single)
;;

(* the constant factor of an action that only multiplies its operand *)
let scale source build rule =
  let factor context : Polyglot_action.Ast.statement list -> int64 option = function
    | [ Do (Assign (Result, Binary (Mul, Slot 1, e))) ] ->
      Option.map (fun (n, _) -> Z.to_int64 n) (R.constant context e)
    | _ -> None
  in
  action source build rule factor
;;

(* a later copy or computation can accept less than the field written by the parser *)
let effective source (rule : Grammar.rule) =
  let copy = Evidence.excerpt source in
  match rule.lhs, List.filter (( <> ) "';'") rule.rhs with
  | "channel_item_", [ "PREFERENCE"; "expr" ] ->
    Some
      ( 65535L
      , [ Evidence.member source "nest/protocol.h" "channel" "u16 preference;"
        ; copy
            "nest/proto.c"
            "c->preference = cf->preference;\n\
             c->debug = cf->debug;\n\
             c->merge_limit = cf->merge_limit;"
        ; copy
            "nest/proto.c"
            "c->merge_limit = cf->merge_limit;\nc->preference = cf->preference;"
        ] )
  | "evpn_proto_item", [ "VNI"; "expr" ] ->
    let limit, origin = Evidence.bound source "lib/evpn.h" "EVPN_VNI_MAX" in
    Some (Int64.of_int limit, [ origin ])
  | "ospf_proto_item", [ "ECMP"; "bool"; "LIMIT"; "expr" ] ->
    let path = "proto/ospf/ospf.c" in
    Some
      ( 255L
      , [ Evidence.member source "proto/ospf/ospf.h" "ospf_proto" "u8 ecmp;"
        ; copy path "p->ecmp = c->ecmp;"
        ; copy path "p->ecmp = new->ecmp;"
        ] )
  | "bgp_proto", [ "bgp_proto"; "ALLOW"; "LOCAL"; "AS"; "expr" ] ->
    Some (2147483646L, [ copy "proto/bgp/attrs.c" "int num = p->cf->allow_local_as + 1;" ])
  | _ -> None
;;

let integer source build (rule : Grammar.rule) slot =
  match rule.lhs, rule.rhs with
  | "bmp_proto", [ "bmp_proto"; "TX"; "BUFFER"; "LIMIT"; "expr"; "';'" ] ->
    if
      Build.code rule
      <> "BMP_CFG->tx_pending_limit=$5*(u64)(1<<20)/page_size;if($5<1)cf_error();"
    then None
    else (
      (* A MiB needs at most 1024 pages on any supported allocator. *)
      let page = Evidence.excerpt source "sysdep/unix/alloc.c" in
      Some
        ( [ 1L, Int64.shift_right_logical uint 10 ]
        , [ page
              "if ((u64_popcount(page_size) == 1) && (page_size >= (1 << 10)) && \
               (page_size <= (1 << 18)))"
          ; page "page_size = 4096;"
          ; Evidence.member source "proto/bmp/bmp.h" "bmp_config" "uint tx_pending_limit;"
          ] ))
  | _ ->
    stored source build rule slot
    |> Option.map (fun (ranges, origins) ->
      match effective source rule with
      | None -> ranges, origins
      | Some (most, extra) ->
        ( List.filter_map
            (fun (lo, hi) -> if lo > most then None else Some (lo, min hi most))
            ranges
        , extra @ origins ))
;;

let description (rule : Grammar.rule) name =
  match rule.lhs, name with
  | "cli", "cli" ->
    Some
      "Use a dedicated socket path. BIRD removes the previous path before opening the \
       listener. Linux allows 107 bytes plus the terminator."
  | "debug_unix", "watchdog-timeout"
    when String.includes ~affix:"+999999)TO_S;" (Build.code rule) ->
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
