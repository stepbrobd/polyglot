open Polyglot
open Polyglot_bison
module D = Polyglot_action.Declarations
module R = Polyglot_action.Range

(* BIRD reports its own later checks when it reads the file. These values would instead
   be changed silently or crash it. Each condition belongs to the field that stores the
   operand, so it holds in every rule that writes the field *)
let guards =
  [ "EVPN_CFG->vni", "> EVPN_VNI_MAX"
  ; (* the AS path check adds one to the signed field *)
    "BGP_CFG->allow_local_as", ">= 0x7fffffff"
  ; (* the scheduler takes a remainder modulo the period *)
    "this_table->gc_period", "== 0"
  ; (* the netlink functions take both as a signed int *)
    "THIS_KRT->sys.table_id", "> 0x7fffffff"
  ; "THIS_KRT->sys.netlink_rx_buffer", "> 0x7fffffff"
  ; (* the benchmark shifts a 32-bit one by the exponent *)
    "PERF_CFG->from", "> 31"
  ; "PERF_CFG->to", "> 31"
  ]
;;

let stores =
  let store = Re.Perl.compile_pat {|([\w.>-]+)=(?:\(\w+\))?\$(\d+);|} in
  fun rule ->
    Re.all store (Build.code rule)
    |> List.map (fun m -> Re.Group.get m 1, Re.Group.get m 2)
;;

let missing rule =
  let guard (field, slot) =
    List.assoc_opt field guards
    |> Option.map (fun condition ->
      Printf.sprintf "if ($%s %s) cf_error();" slot condition)
  in
  List.filter_map guard (stores rule) |> String.concat ""
;;

(* a renamed field would lose its condition and widen the published range *)
let check_guards (build : Build.t) =
  let base field = Option.map fst (String.split_first ~sep:"->" field) in
  let stored =
    List.concat_map
      (fun (rule, active) -> if active then List.map fst (stores rule) else [])
      build.rules
  in
  let bases = List.map base stored in
  List.iter
    (fun (field, _) ->
       if List.mem (base field) bases && not (List.mem field stored)
       then Source.fail "no BIRD action stores the guarded field %s" field)
    guards
;;

let field structure name : Polyglot_action.Ast.expr =
  Member (Cast (structure, Other []), name)
;;

(* parse an action and record the declarations that give it meaning *)
let action build (rule : Grammar.rule) apply =
  let t = build.Build.declarations in
  let evidence = ref [] in
  let note found =
    Option.map
      (fun (value, origins) ->
         evidence := origins @ !evidence;
         value)
      found
  in
  let macro = function
    (* the smallest page that BIRD supports gives the smallest limit in MiB *)
    | "page_size" -> Some "1024"
    | name -> D.macro t name |> Option.map (fun (body, at) -> body, [ at ]) |> note
  in
  let typedef name = note (D.integer t name) in
  (* a protocol copies a setting to the field of the same name in its runtime state. A
     copy of unknown type leaves the stored value unknown *)
  let runtime structure name =
    match String.split_first ~sep:"_config" structure with
    | Some (stem, _) ->
      List.map (fun s -> field s name) [ stem; stem ^ "_proto" ]
      |> List.filter (fun copy -> Option.is_some (D.declared t copy))
      |> List.map (fun copy -> note (D.storage t copy))
    | None -> []
  in
  let storage : Polyglot_action.Ast.expr -> R.integer list = function
    (* THEAD(kind, list) yields the first element of a typed list *)
    | Member (Call (Name "THEAD", Name kind :: _), name) ->
      Option.to_list (note (D.storage t (field ("struct " ^ kind) name)))
    | Member (base, name) as target ->
      let structure = Option.fold ~none:"" ~some:fst (D.declared t base) in
      let types = note (D.storage t target) :: runtime structure name in
      if List.for_all Option.is_some types then List.filter_map Fun.id types else []
    | _ -> []
  in
  let parse macro = Polyglot_action.Lexer.parse ~macro ~is_type:(D.is_type t) in
  let context =
    R.
      { typedef
      ; storage
      ; accepts = Fun.const None
      ; error = "cf_error"
      ; silent = [ "cf_warn" ]
      }
  in
  let accepts name =
    let ( let* ) = Option.bind in
    let* kind, parameter, body = note (D.checker t name) in
    let* operand = typedef kind in
    let* statements =
      parse (fun name -> if name = parameter then Some "$1" else macro name) body
    in
    Option.map (fun set -> operand, set) (R.derive context ~slot:1 ~operand statements)
  in
  Option.value ~default:"" rule.action ^ missing rule
  |> parse macro
  |> Fun.flip Option.bind (apply { context with accepts })
  |> Option.map (fun value ->
    let origins =
      List.filter (fun (o : Schema.origin) -> o.path <> Build.grammar_path) !evidence
    in
    value, List.sort_uniq compare origins)
;;

(* Values that the action accepts and stores unchanged. None leaves the operand as a
   grammar tree because some effect on it is outside the model. *)
let stored build (rule : Grammar.rule) slot =
  action build rule (fun context statements ->
    let ( let* ) = Option.bind in
    let* tag = Option.join (List.assoc_opt (List.nth rule.rhs (slot - 1)) build.tags) in
    let* operand = List.nth_opt (context.storage (field "%union" tag)) 0 in
    R.derive context ~slot ~operand statements)
;;

(* the value of an action that otherwise only checks its operands and sets one field *)
let setting build rule =
  let open Polyglot_action.Ast in
  let check = function
    | If (_, [ Do (Call (Name "cf_error", _)) ], []) | Do (Call (Name "cf_warn", _)) ->
      true
    | _ -> false
  in
  action build rule (fun (_ : R.context) statements ->
    match List.filter (Fun.negate check) statements with
    | [ Do (Assign (Member _, Assign _)) ] -> None
    | [ Do (Assign (Member _, value)) ] -> Some value
    | _ -> None)
  |> Option.map fst
;;

(* the constant factor of an action that only multiplies its operand *)
let scale build rule =
  action build rule (fun context -> function
    | [ Do (Assign (Result, Binary (Mul, Slot 1, e))) ] ->
      Option.map (fun (n, _) -> Z.to_int64 n) (R.constant context e)
    | _ -> None)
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
  | "bfd_proto_item", "express-thread-group" ->
    Some
      "BIRD accepts this keyword only when the file declares its thread groups and none \
       is named express."
  | "rip_proto_item", "infinity" ->
    Some "BIRD stores the metric in an unsigned byte. RIPng reserves 255 for next hops."
  | _
    when String.includes
           ~affix:"option is deprecated"
           (Option.value ~default:"" rule.action) -> Some "BIRD deprecates this spelling."
  | _ -> None
;;

let text source build (evidence : Evidence.t) (rule : Grammar.rule) =
  let origins = Build.plain build "text" "TEXT" :: evidence.quoted in
  let make ?(min_length = 0) ?(forbid = "") limit extra =
    let max_length = min limit evidence.text_length in
    Schema.Quoted { min_length; max_length; forbid }, origins @ extra
  in
  let code = Build.code rule in
  (* an unknown action or a missing premise keeps the grammar tree and claims no length *)
  let known allowed bound =
    let tree = Schema.Syntax "text", [] in
    if List.mem code allowed
    then Source.protect bound |> Result.value ~default:tree
    else tree
  in
  let interface allowed =
    known allowed (fun () ->
      make
        15
        [ Evidence.member source "nest/iface.h" "iface" "char name[16];"
        ; Evidence.excerpt
            source
            "nest/iface.c"
            "strncpy(i->name, name, sizeof(i->name)-1);"
        ])
  in
  match rule.lhs, rule.rhs with
  | "cli", [ "CLI"; "text"; "cli_opts" ] ->
    known
      [ "this_cli_config->name=$2;cli_config_add_tail(&new_config->cli,this_cli_config);this_cli_config=NULL;"
      ]
    @@ fun () ->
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
    known
      [ "if(strchr($4,))cf_error();if(strlen($4)>(SYM_MAX_LEN-16))cf_error();BGP_CFG->dynamic_name=$4;"
      ]
      (fun () -> make ~forbid:"%" (evidence.max_length - 16) evidence.bounds)
  | ( "bmp_proto"
    , [ "bmp_proto"; "SYSTEM"; (("NAME" | "DESCRIPTION") as field); "text"; "';'" ] ) ->
    let target = if field = "NAME" then "sys_name" else "sys_descr" in
    known
      [ "if(!$4||(strlen($4)==0))cf_error();elseif(strlen($4)>MIB_II_STR_LEN)cf_error();BMP_CFG->"
        ^ target
        ^ "=$4;"
      ]
    @@ fun () ->
    let limit, at = Evidence.bound source "proto/bmp/bmp.h" "MIB_II_STR_LEN" in
    make ~min_length:1 limit [ at ]
  | "proto_item", [ "VRF"; "text" ] ->
    let assign = "this_proto->vrf=if_get_by_name($2);" in
    interface [ assign; assign ^ "this_proto->vrf_set=1;" ]
  | "kbr_proto_item", [ "BRIDGE"; "DEVICE"; "text" ] ->
    interface [ "KBR_CFG->bridge_dev=if_get_by_name($3);" ]
  | "bgp_proto", [ "bgp_proto"; "INTERFACE"; "text"; "';'" ] ->
    interface [ "BGP_CFG->iface=if_get_by_name($3);" ]
  | _ when String.includes ~affix:"if_get_by_name(" code -> interface []
  (* BIRD alone checks a constant, so offer one where no tighter bound applies *)
  | _ ->
    let kind, origins = make evidence.text_length [] in
    Or_symbol kind, origins @ Evidence.constant build evidence "text" ("T_STRING", "s")
;;
