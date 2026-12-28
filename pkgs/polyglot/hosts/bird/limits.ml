open Polyglot
open Polyglot_bison

let compact = Re.replace_string (Re.Perl.compile_pat {|\s+|}) ~by:""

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

(* The RIP parser stores both metrics in bytes without checking for truncation. *)
let rip source (rule : Grammar.rule) field =
  let header = "proto/rip/rip.h" in
  let declaration = "#define RIP_CFG ((struct rip_config *) this_proto)" in
  let lines =
    Source.read source header |> Grammar.c_code |> Build.lines |> List.map String.trim
  in
  let n = List.find_index (String.equal "struct rip_config") lines in
  let start =
    match n with
    | Some i -> i
    | None -> Source.fail "missing struct rip_config in %s" header
  in
  let fields = List.drop start lines |> List.take_while (fun s -> s <> "};") in
  let at =
    match List.find_index (String.equal ("u8 " ^ field ^ ";")) fields with
    | Some index -> Schema.origin header (start + 1) ~last:(start + index + 1)
    | None -> Source.fail "unknown RIP field width for %s" field
  in
  ( [ 0L, 255L ]
  , [ at
    ; Evidence.excerpt source rule.origin.path declaration
    ; Evidence.excerpt source "sysdep/config.h" "typedef uint8_t u8;"
    ] )
;;

let integer source (rule : Grammar.rule) slot =
  let action = Option.value ~default:"" rule.action |> Grammar.c_code |> compact in
  match rule.lhs, rule.rhs, action with
  | "rip_proto_item", [ "INFINITY"; "expr" ], "RIP_CFG->infinity=$2;" ->
    rip source rule "infinity"
  | "rip_proto_item", [ "ECMP"; "bool"; "LIMIT"; "expr" ], "RIP_CFG->ecmp=$2?$4:0;" ->
    rip source rule "ecmp"
  | "rip_proto_item", [ "INFINITY"; "expr" ], _
  | "rip_proto_item", [ "ECMP"; "bool"; "LIMIT"; "expr" ], _ ->
    Source.fail "stale RIP field width for %s" (Grammar.describe rule)
  | _ -> restrict source (string_of_int slot) action
;;
