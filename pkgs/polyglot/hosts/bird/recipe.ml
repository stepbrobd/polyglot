open Polyglot
open Schema

let version = "3.4.1"

let check_source source =
  if String.trim (Source.read source "VERSION") <> version
  then Source.fail "expected BIRD %s" version;
  let check path expected =
    if Source.digest (Source.read source path) <> expected
    then Source.fail "stale BIRD %s source assertion for %s" version path
  in
  check
    Build.lexer_path
    "45043937164889da9552303988f441b5c1863ea9fae438be4498eb831921ada9";
  check
    "sysdep/unix/krt.c"
    "206675af4f0a156dd0085a06704f43fa519bb51b7d96062aceff09ac15d3ef59"
;;

let uint32 = Integer [ 0L, 4294967295L ]

let bgp build ?action tail =
  Build.rule build ?action "bgp_proto" ("bgp_proto " ^ tail ^ " ';'")
;;

let hold_time build =
  let action =
    {|BGP_CFG->hold_time = $4; if (($4 && $4<3) || ($4>65535)) cf_error("Hold time must be in range 3-65535 or zero");|}
  in
  bgp build ~action "HOLD TIME expr", Integer [ 0L, 0L; 3L, 65535L ]
;;

let error_wait_time build =
  let action =
    "BGP_CFG->error_delay_time_min = $5; BGP_CFG->error_delay_time_max = $7;"
  in
  bgp build ~action "ERROR WAIT TIME expr ',' expr"
;;

let identifier source =
  let path = "conf/conf.h" in
  let pattern = Re.Perl.compile_pat {|^#define SYM_MAX_LEN ([0-9]+)$|} in
  Source.read source path
  |> String.split_on_char '\n'
  |> List.mapi (fun n line ->
    Option.map
      (fun groups ->
         let digits = Re.Group.get groups 1 in
         match int_of_string_opt digits with
         | Some max_length -> Identifier { max_length }, origin path (n + 1)
         | None -> Source.fail "invalid SYM_MAX_LEN %s" digits)
      (Re.exec_opt pattern line))
  |> List.filter_map Fun.id
  |> Build.unique "SYM_MAX_LEN"
;;

let project build manual (identifier, limit) =
  let rule = Build.rule build in
  let keyword = Build.keyword build in
  (* lexical spans are relative to the reviewed flex input above *)
  let lexer line last = origin Build.lexer_path line ~last in
  let number = [ rule "expr" "NUM"; lexer 307 316 ] in
  let address = lexer 252 256 in
  let word = [ lexer 125 128; lexer 338 340; lexer 724 745 ] in
  let make ?cardinality ?review name anchor tokens origins args body =
    let words, spellings = List.split (List.map keyword tokens) in
    let origins = origins @ spellings @ word in
    let docs = Manual.lookup manual anchor in
    let prefix = Literal (String.concat " " words ^ " ") in
    form ?cardinality ?review ~docs ~origins name args (prefix :: body)
  in
  let scalar ?review name anchor tokens origins kind =
    make
      ?review
      name
      anchor
      tokens
      origins
      [ "value", kind ]
      [ Argument "value"; Literal ";" ]
  in
  let bgp = bgp build in
  let hold =
    let production, kind = hold_time build in
    scalar
      "hold-time"
      "bgp-hold-time"
      [ "HOLD"; "TIME" ]
      ~review:
        "The hold_time action accepts zero and 3 through 65535. Use decimal literals."
      (production :: number)
      kind
  in
  let passive =
    let yes, on = keyword "ON" in
    let no, off = keyword "OFF" in
    scalar
      "passive"
      "bgp-passive"
      [ "PASSIVE" ]
      ~review:"Use the explicit switch spellings with values 1 and 0."
      [ bgp "PASSIVE bool" ~action:"BGP_CFG->passive = $3;"
      ; rule "bool" "ON" ~action:"$$ = 1;"
      ; rule "bool" "OFF" ~action:"$$ = 0;"
      ; on
      ; off
      ]
      (Boolean { yes; no })
  in
  let wait =
    make
      "error-wait-time"
      "bgp-error-wait-time"
      [ "ERROR"; "WAIT"; "TIME" ]
      ~review:
        "The action assigns slot 5 to error_delay_time_min and slot 7 to \
         error_delay_time_max."
      (error_wait_time build :: number)
      [ "lower", uint32; "upper", uint32 ]
      [ Argument "lower"; Literal ", "; Argument "upper"; Literal ";" ]
  in
  let local =
    scalar
      "local-as"
      "bgp-local"
      [ "LOCAL"; "AS" ]
      (bgp "LOCAL bgp_loc_opts"
       :: rule "bgp_loc_opts" ""
       :: rule "bgp_loc_opts" "bgp_loc_opts AS expr" ~action:"BGP_CFG->local_as = $3;"
       :: number)
      uint32
  in
  let neighbor =
    let as_word, as_origin = keyword "AS" in
    make
      "neighbor"
      "bgp-neighbor"
      [ "NEIGHBOR" ]
      (bgp "NEIGHBOR ipa ipa_scope bgp_nbr_opts"
       :: rule "ipa" "IP4"
       :: rule "ipa_scope" ""
       :: rule "bgp_nbr_opts" ""
       :: rule "bgp_nbr_opts" "bgp_nbr_opts AS expr" ~action:"BGP_CFG->remote_as = $3;"
       :: as_origin
       :: address
       :: number)
      [ "address", Ipv4; "as", uint32 ]
      [ Argument "address"; Literal (" " ^ as_word ^ " "); Argument "as"; Literal ";" ]
  in
  let ipv4 =
    make
      "ipv4"
      "bgp-channel-config"
      [ "IPV4" ]
      [ bgp "bgp_proto_channel"
      ; rule "bgp_proto_channel" "bgp_channel_start bgp_channel_opt_list bgp_channel_end"
      ; rule "bgp_channel_start" "bgp_afi"
      ; rule "bgp_afi" "IPV4" ~action:"$$ = BGP_AF_IPV4;"
      ; rule "bgp_channel_opt_list" "'{' bgp_channel_opts '}'"
      ; rule "bgp_channel_opts" ""
      ; rule "bgp_channel_opts" "bgp_channel_opts bgp_channel_item ';'"
      ; rule "bgp_channel_end" ""
      ]
      [ "value", Block "ipv4" ]
      [ Literal "{\n"; Argument "value"; Literal "\n};" ]
  in
  let policy name token action =
    let all, accept = keyword "ALL" in
    let none, reject = keyword "NONE" in
    scalar
      name
      ("proto-" ^ name)
      [ token ]
      [ rule "channel_item_" (token ^ " imexport") ~action
      ; rule "channel_item" "channel_item_"
      ; rule "bgp_channel_item" "channel_item"
      ; rule "imexport" "ALL" ~action:"$$ = FILTER_ACCEPT;"
      ; rule "imexport" "NONE" ~action:"$$ = FILTER_REJECT;"
      ; accept
      ; reject
      ]
      (Enum [ all; none ])
  in
  let root =
    [ rule "config" "conf_entries END"
    ; rule "conf_entries" ""
    ; rule "conf_entries" "conf_entries conf"
    ]
  in
  let router =
    scalar
      "router-id"
      "opt-router-id"
      [ "ROUTER"; "ID" ]
      ([ rule "conf" "rtrid"
       ; rule "rtrid" "ROUTER ID idval ';'" ~action:"new_config->router_id = $3;"
       ; rule "idval" "IP4"
       ; address
       ]
       @ root)
      Ipv4
  in
  let protocol ?cardinality ?(extra = []) anchor token lhs args body =
    let start = lhs ^ "_start" in
    make
      ?cardinality
      ~review:
        "Use an unquoted identifier. BIRD resolves reserved and previously defined names."
      ("protocol-" ^ anchor)
      anchor
      [ "PROTOCOL"; token ]
      ([ rule "proto" (lhs ^ " '}'")
       ; rule lhs (start ^ " proto_name '{'")
       ; rule start ("proto_start " ^ token)
       ; rule "conf" "proto"
       ; rule "proto_start" "PROTOCOL"
       ; rule "proto_name" "symbol"
       ; rule "symbol" "CF_SYM_UNDEFINED"
       ; lexer 592 594
       ; limit
       ]
       @ extra
       @ root)
      (("name", identifier) :: args)
      (Argument "name" :: body)
  in
  let device =
    protocol
      ~extra:[ origin "sysdep/unix/krt.c" 224 ~last:228 ]
      "device"
      "DEVICE"
      "kif_proto"
      []
      [ Literal " { }" ]
  in
  let peer =
    protocol
      ~cardinality:Many
      "bgp"
      "BGP"
      "bgp_proto"
      [ "body", Block "bgp" ]
      [ Literal " {\n"; Argument "body"; Literal "\n}" ]
  in
  let import = policy "import" "IMPORT" "this_channel->in_filter = $2;" in
  let export = policy "export" "EXPORT" "this_channel->out_filter = $2;" in
  [ { id = "root"; view = Ordered; forms = [ router; device; peer ] }
  ; { id = "bgp"; view = Named; forms = [ local; neighbor; hold; passive; wait; ipv4 ] }
  ; { id = "ipv4"; view = Named; forms = [ import; export ] }
  ]
;;

let exclusions (build : Build.t) scopes =
  let used =
    List.concat_map
      (fun scope -> List.concat_map (fun form -> form.origins) scope.forms)
      scopes
  in
  (* report each visible alternative and count the remaining rules by source *)
  let module Counts = Map.Make (String) in
  let add (entries, counts) ((r : Grammar.rule), active) =
    let origin = r.origin in
    let exclude scope reason =
      { scope; name = Build.describe r; reason; origin } :: entries, counts
    in
    let count reason =
      let key = reason ^ " in " ^ origin.path in
      let increment = function
        | None -> Some (1, origin)
        | Some (n, first) -> Some (n + 1, first)
      in
      entries, Counts.update key increment counts
    in
    if List.mem origin used
    then entries, counts
    else if r.lhs = "config" && not active
    then exclude "root" "CLI branch"
    else if not active
    then count "outside configuration"
    else if List.mem "INVALID_TOKEN" r.rhs
    then exclude "root" "dummy rule without a lexer token"
    else (
      match r.lhs with
      | "conf" | "proto" | "rtrid" | "kif_proto" -> exclude "root" "outside recipe"
      | "bgp_proto" | "bgp_loc_opts" | "bgp_nbr_opts" | "bgp_afi" ->
        exclude "bgp" "outside recipe"
      | "bool" | "expr" -> exclude "bgp" "outside canonical literal subset"
      | "bgp_channel_item" | "channel_item_" | "imexport" ->
        exclude "ipv4" "outside recipe"
      | _ -> count "internal grammar")
  in
  let entries, counts = List.fold_left add ([], Counts.empty) build.rules in
  let summaries =
    Counts.bindings counts
    |> List.map (fun (name, (n, origin)) ->
      { scope = "root"; name; reason = Printf.sprintf "%d productions" n; origin })
  in
  List.rev_append entries summaries
;;
