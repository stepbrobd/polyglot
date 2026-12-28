open Polyglot
open Polyglot_bison
open Schema

(* the fields of the peer query. only the neighbor statement writes the first group *)
let remote = [ "remote_ip"; "remote_port"; "remote_as"; "peer_type" ]

let reported =
  remote
  @ [ "local_ip"
    ; "local_port"
    ; "local_as"
    ; "disabled"
    ; "hold_time"
    ; "multihop"
    ; "connect_delay_time"
    ]
;;

let word = Re.Perl.compile_pat {|\w+|}

(* the parser keeps the current peer and channel in static variables, so only its own
   macros and functions can give them another name *)
let aliases source =
  let definition =
    Re.Perl.compile_pat
      ~opts:[ `Multiline ]
      {|^#define\s+(\w+)((?:.*\\\n)*.*)$|^(\w+)\([^;{}]*\)\s*\{((?:.|\n)*?)\n\}|}
  in
  let definitions =
    match String.split_first ~sep:"\n%}" (Source.read source Build.grammar_path) with
    | None -> Source.fail "missing BIRD prelude in %s" Build.grammar_path
    | Some (prelude, _) ->
      Re.all definition (Polyglot_c.active prelude)
      |> List.map (fun m ->
        let name, body = if Re.Group.test m 1 then 1, 2 else 3, 4 in
        Re.Group.get m name, Re.matches word (Re.Group.get m body))
  in
  let rec close names =
    let reaches (name, body) =
      (not (List.mem name names)) && List.exists (fun w -> List.mem w names) body
    in
    match List.filter reaches definitions with
    | [] -> names
    | more -> close (List.map fst more @ names)
  in
  close [ "this_proto"; "this_channel" ]
;;

(* code can use any other setting of the peer, but it must not write a reported field or
   pass the peer on. the reviewed calls register or check a channel *)
let neutral names =
  let access = Re.Perl.compile_pat {|\b(\w+)->(?:c\.)?(\w+)|} in
  let hidden = [ "c"; "parent"; "proto" ] @ reported in
  let reviewed =
    Re.Perl.compile_pat
      {|ipa_nonzero\(BGP_CFG->remote_ip\)|\bthis_channel=(?:NULL;|channel_config_get\([^;()]*,this_proto\);)|mpls_channel_postconfig\(this_channel\);|}
  in
  let drop m =
    let base, field = Re.Group.get m 1, Re.Group.get m 2 in
    if List.mem base names && not (List.mem field hidden) then "" else Re.Group.get m 0
  in
  fun code ->
    Re.replace_string reviewed ~by:"" code
    |> Re.replace access ~f:drop
    |> Re.matches word
    |> List.for_all (fun w -> not (List.mem w names))
;;

(* BIRD fills in two fields after the last statement, as the query does *)
let postconfigured source =
  let store =
    Re.Perl.compile_pat {|\bcf->(?:c\.)?(\w+)(?:[-+*/%&\|^]|<<|>>)?=[^=]|&cf->(\w+)|}
  in
  let active = Polyglot_c.active (Source.read source "proto/bgp/bgp.c") in
  match String.split_first ~sep:"\nbgp_postconfig(" active with
  | None -> false
  | Some (_, rest) ->
    let body = Option.fold ~none:rest ~some:fst (String.split_first ~sep:"\n}" rest) in
    let fields =
      Re.all store (Build.compact body)
      |> List.map (fun m -> Re.Group.get m (if Re.Group.test m 1 then 1 else 2))
      |> List.filter (fun field -> List.mem field reported)
    in
    fields = [ "remote_as"; "multihop" ]
;;

(* the forms of a peer determine the reported fields when each write comes from the
   statement that a form cites, and no form hides one inside a tree *)
let modeled source build forms =
  let names = aliases source in
  let neutral = neutral names in
  let store =
    Re.Perl.compile_pat
      {|^((?:if\([^;{]*\)cf_error\([^;]*\);)*)(\w+)->(\w+)=(\$\d+|\w+);(.*)$|}
  in
  let writes (f : form) field =
    if List.mem field remote then f.name = "neighbor" else f.assigns = Some field
  in
  (* Headers and Peer compare the constants with those of the query *)
  let cites (r : Grammar.rule) field value (f : form) =
    writes f field
    && List.mem r.origin f.origins
    && (field = "peer_type"
        ||
        match f.args with
        | [ (_, Optional_arg _) ] -> true
        | args -> String.starts_with ~prefix:"$" value = (args <> []))
  in
  let action (r : Grammar.rule) =
    let code = Build.code r in
    let rest =
      match Re.exec_opt store code |> Option.map Re.Group.all with
      | Some [| _; guards; base; field; value; rest |]
        when List.mem base names && List.exists (cites r field value) forms ->
        guards ^ rest
      | _ -> code
    in
    neutral rest
    && List.for_all (fun m -> neutral (Build.compact (Polyglot_c.active m))) r.midrules
  in
  (* Headers also compares the actions that create, name and copy a peer *)
  let compared (r : Grammar.rule) =
    List.mem r.lhs [ "bgp_proto_start"; "proto_start"; "proto_name" ]
  in
  let closing =
    List.filter_map
      (fun ((r : Grammar.rule), active) ->
         if active && r.lhs <> "bgp_proto" && List.mem "bgp_proto" r.rhs
         then Some r
         else None)
      build.Build.rules
  in
  let rec tree = function
    | Optional_arg { item; _ } | Or_token { item; _ } -> tree item
    | Syntax start -> Some start
    | _ -> None
  in
  let readable (f : form) =
    let trees = List.filter_map (fun (_, kind) -> tree kind) f.args in
    match f.name, f.assigns with
    | "statements", _ -> true
    | "neighbor", _ -> trees = []
    | "direct", _ -> f.args = []
    | _, Some field when List.mem field reported ->
      trees = [] && List.map fst f.args = [ "value" ] && not (List.mem field remote)
    | _ ->
      List.for_all
        (fun start ->
           List.for_all (fun r -> neutral (Build.code r)) (Build.below build start))
        trees
  in
  postconfigured source
  && List.for_all readable forms
  && Build.below build "bgp_proto" @ closing
     |> List.filter (Fun.negate compared)
     |> List.for_all action
;;
