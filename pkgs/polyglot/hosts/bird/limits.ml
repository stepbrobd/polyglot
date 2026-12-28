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
      |> Grammar.c_code
      |> Build.lines
      |> List.filter_mapi (fun n line ->
        Option.map
          (fun m -> Re.Group.get m 1, Schema.origin path (n + 1))
          (Re.exec_opt alias line))
      |> Build.unique "RPKI_MAX_VERSION"
    in
    let upper, at = Evidence.bound source path name in
    Int64.of_int upper, [ source_line; at ]
  | value -> Int64.of_string value, []
;;

(* Only unconditional single-slot comparisons with cf_error restrict a value.
   A conjunction or a condition on another argument needs a different model. *)
let guard = Re.Perl.compile_pat {|(?:^|;)if\(([\$0-9A-Z_()=<>|]+)\)cf_error\(|}
let checked16 = Re.Perl.compile_pat {|(?:^|;)check_u16\(\$(\d+)\);|}

let comparison =
  Re.Perl.compile_pat {|^\$(\d+)([<>]=?)(0|[1-9][0-9]{0,9}|RPKI_MAX_VERSION)$|}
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

let restrict source slot action =
  let lower = 0L
  and upper = 4294967295L in
  let bound (lo, hi, origins) condition =
    let condition =
      if
        String.starts_with ~prefix:"(" condition && String.ends_with ~suffix:")" condition
      then String.sub condition 1 (String.length condition - 2)
      else condition
    in
    match Re.exec_opt comparison condition with
    | Some m when Re.Group.get m 1 = slot ->
      let n, at = literal source (Re.Group.get m 3) in
      (match Re.Group.get m 2 with
       | "<" -> max lo n, hi, at @ origins
       | "<=" -> max lo (Int64.succ n), hi, at @ origins
       | ">" -> lo, min hi n, at @ origins
       | _ -> lo, min hi (Int64.pred n), at @ origins)
    | _ -> lo, hi, origins
  in
  let start =
    if Re.all checked16 action |> List.exists (fun m -> Re.Group.get m 1 = slot)
    then
      ( lower
      , 65535L
      , [ Evidence.excerpt
            source
            "conf/confbase.Y"
            {|check_u16(uint val)
{
  if (val > 0xFFFF)
    cf_error("Value %u out of range (0-65535)", val);
}|}
        ] )
    else lower, upper, []
  in
  let test acc m =
    Re.split (Re.compile (Re.str "||")) (Re.Group.get m 1) |> List.fold_left bound acc
  in
  let lo, hi, origins = List.fold_left test start (Re.all guard action) in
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

let integer source (rule : Grammar.rule) slot =
  let code = Option.value ~default:"" rule.action |> Grammar.c_code in
  let check expected =
    if Build.compact code <> expected
    then Source.fail "stale field assignment for %s" (Grammar.describe rule)
  in
  let byte origins =
    ( [ 0L, 255L ]
    , Evidence.excerpt source "sysdep/config.h" "typedef uint8_t u8;" :: origins )
  in
  match rule.lhs, rule.rhs with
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
      :: Evidence.excerpt source "sysdep/config.h" "typedef unsigned int uint;"
      :: storage source rule "bmp" "uint tx_pending_limit;" )
  | _ -> restrict source (string_of_int slot) (straight_line code)
;;

let description = function
  | "bmp_proto", "tx-buffer-limit" ->
    Some
      "MiB. Limit the page count to 32 bits for all supported page sizes, including 1 \
       KiB."
  | ("ospf_proto_item" | "rip_proto_item"), ("ecmp-limit" | "infinity") ->
    Some "BIRD stores this value in an unsigned byte."
  | _ -> None
;;

let text source build (evidence : Evidence.t) (rule : Grammar.rule) slot =
  let origins = Build.plain build "text" "TEXT" :: evidence.quoted in
  let make ?(min_length = 0) ?(forbid = "") limit extra =
    let max_length = min limit evidence.text_length in
    Schema.Quoted { min_length; max_length; forbid }, origins @ extra
  in
  let code = Build.code rule in
  let interface = Printf.sprintf "if_get_by_name($%d)" slot in
  match rule.lhs, rule.rhs with
  | "bgp_proto", [ "bgp_proto"; "DYNAMIC"; "NAME"; "text"; "';'" ] ->
    make ~forbid:"%" (evidence.max_length - 16) evidence.bounds
  | "bmp_proto", [ "bmp_proto"; "SYSTEM"; ("NAME" | "DESCRIPTION"); "text"; "';'" ] ->
    if
      not
        (String.starts_with
           ~prefix:
             "if(!$4||(strlen($4)==0))cf_error();elseif(strlen($4)>MIB_II_STR_LEN)cf_error();"
           code)
    then Source.fail "unknown BMP text checks in %s" (Grammar.describe rule);
    let limit, at = Evidence.bound source "proto/bmp/bmp.h" "MIB_II_STR_LEN" in
    make ~min_length:1 limit [ at ]
  | _ when String.includes ~affix:interface code ->
    make
      15
      [ Evidence.member source "nest/iface.h" "iface" "char name[16];"
      ; Evidence.excerpt
          source
          "nest/iface.c"
          "strncpy(i->name, name, sizeof(i->name)-1);"
      ]
  | _ -> make evidence.text_length []
;;
