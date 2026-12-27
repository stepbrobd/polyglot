open Polyglot
open Schema

let uint32 = Integer Scalars.uint32

let bgp build ?action tail =
  Build.rule build ?action "bgp_proto" ("bgp_proto " ^ tail ^ " ';'")
;;

let error_wait_time build =
  let action =
    "BGP_CFG->error_delay_time_min = $5; BGP_CFG->error_delay_time_max = $7;"
  in
  bgp build ~action "ERROR WAIT TIME expr ',' expr"
;;

let program max_length =
  let infix symbol nonzero =
    { emit =
        [ Literal "("; Argument "left"; Literal symbol; Argument "right"; Literal ")" ]
    ; nonzero
    }
  in
  let parameter = [ Argument "type"; Literal " "; Argument "name" ] in
  { scalar = "int"
  ; max_length
  ; minimum = 0L
  ; maximum = 4294967295L
  ; operators = [ "plus", infix " + " false; "divide", infix " / " true ]
  ; attributes = [ "bgp_med", { optional = true; writable = true } ]
  ; parameter
  ; parameter_sep = "; "
  ; local = parameter @ [ Literal ";\n" ]
  ; assign = [ Argument "target"; Literal " = "; Argument "value"; Literal ";" ]
  ; return_value = [ Literal "return "; Argument "value"; Literal ";" ]
  ; exits = [ "accept", "accept;"; "reject", "reject;" ]
  ; call = [ Argument "name"; Literal "("; Argument "args"; Literal ")" ]
  ; call_sep = ", "
  ; statement_sep = "\n"
  }
;;

let project source build docs (evidence : Evidence.t) =
  let manual = Manual.lookup docs in
  let max_length = evidence.max_length in
  let identifier = Identifier { max_length } in
  let program = program max_length in
  let rule = Build.rule build in
  let keyword = Build.keyword build in
  let number = [ Build.plain build "expr" "NUM"; evidence.number ] in
  let address = evidence.address in
  let make ?identity ?cardinality ?review name anchor tokens origins args body =
    let words, spellings = List.split (List.map keyword tokens) in
    let origins = origins @ spellings @ evidence.word in
    let docs = manual anchor in
    let prefix = Literal (String.concat " " words ^ " ") in
    form ?identity ?cardinality ?review ~docs ~origins name args (prefix :: body)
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
  ignore (bgp "HOLD TIME expr");
  ignore (bgp "PASSIVE bool" ~action:"BGP_CFG->passive = $3;");
  let scalars = Scalars.derive source build evidence docs in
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
       :: rule "ipa_scope" "" ~action:"$$ = NULL;"
       :: rule "bgp_nbr_opts" ""
       :: rule "bgp_nbr_opts" "bgp_nbr_opts AS expr" ~action:"BGP_CFG->remote_as = $3;"
       :: as_origin
       :: (Evidence.addresses build evidence @ number))
      [ "address", Ip; "as", uint32 ]
      [ Argument "address"; Literal (" " ^ as_word ^ " "); Argument "as"; Literal ";" ]
  in
  let channel (name, tokens, afi) =
    make
      name
      "bgp-channel-config"
      tokens
      [ bgp "bgp_proto_channel"
      ; rule "bgp_proto_channel" "bgp_channel_start bgp_channel_opt_list bgp_channel_end"
      ; rule "bgp_channel_start" "bgp_afi"
      ; afi
      ; rule "bgp_channel_opt_list" "'{' bgp_channel_opts '}'"
      ; rule "bgp_channel_opts" ""
      ; rule "bgp_channel_opts" "bgp_channel_opts bgp_channel_item ';'"
      ; rule "bgp_channel_end" ""
      ]
      [ "value", Block "channel" ]
      [ Literal "{\n"; Argument "value"; Literal "\n};" ]
  in
  let policy name token action =
    let all, accept = keyword "ALL" in
    let none, reject = keyword "NONE" in
    scalar
      name
      ("proto-" ^ name)
      [ token ]
      ([ rule "channel_item_" (token ^ " imexport") ~action
       ; rule "channel_item" "channel_item_"
       ; rule "bgp_channel_item" "channel_item"
       ; rule "imexport" "ALL" ~action:"$$ = FILTER_ACCEPT;"
       ; rule "imexport" "NONE" ~action:"$$ = FILTER_REJECT;"
       ; accept
       ; reject
       ]
       @ Functions.filter_ref build
       @ evidence.bounds)
      (Named_choice
         { tokens = [ all; none ]; tag = "filter"; prefix = "filter "; max_length })
  in
  let root =
    [ rule "config" "conf_entries END"
    ; rule "conf_entries" ""
    ; rule "conf_entries" "conf_entries conf"
    ]
  in
  let table (name, tokens, origins) =
    make
      ~identity:"name"
      ~cardinality:Many
      ~review:"Declare a named routing table with its default options."
      ("table-" ^ name)
      "opt-table"
      (tokens @ [ "TABLE" ])
      ([ rule
           "table_start"
           "net_type TABLE symbol"
           ~action:"this_table = rt_new_table($3, $1);"
       ; rule "conf" "table"
       ; rule "conf" "';'"
       ; rule "symbol" "CF_SYM_UNDEFINED"
       ; rule "table" "table_start table_sorted table_opt_list"
       ; rule "table_sorted" ""
       ; rule "table_opt_list" ""
       ]
       @ origins
       @ evidence.bounds
       @ root)
      [ "name", identifier ]
      [ Argument "name"; Literal ";" ]
  in
  let tables = List.map table (Families.tables build) in
  let channels = List.map channel (Families.channels build) in
  let table_ref =
    scalar
      ~review:"BIRD checks the table type against the channel."
      "table"
      "proto-table"
      [ "TABLE" ]
      (Families.table_reference build @ evidence.bounds)
      identifier
  in
  let define =
    make
      "define"
      "opt-define"
      [ "DEFINE" ]
      ~identity:"name"
      ~cardinality:Many
      ~review:"Define an unsigned integer constant before referring to it."
      ([ Scalars.definition build
       ; rule "conf" "definition"
       ; rule "symbol" "CF_SYM_UNDEFINED"
       ; evidence.number
       ]
       @ Functions.integer_constant build
       @ evidence.bounds
       @ root)
      [ "name", identifier; "value", uint32 ]
      [ Argument "name"; Literal " = "; Argument "value"; Literal ";" ]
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
      ~identity:"name"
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
       ]
       @ evidence.bounds
       @ extra
       @ root)
      (("name", identifier) :: args)
      (Argument "name" :: body)
  in
  let device =
    protocol
      ~extra:[ evidence.device ]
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
  let functions, filters = Functions.read source build ~evidence ~manual in
  let definition name origins review fields header finish =
    form
      ~identity:"name"
      ~cardinality:Many
      ~review
      ~docs:(manual ("opt-" ^ name))
      ~origins:(origins @ root)
      name
      ([ "name", identifier ] @ fields @ [ "vars", Locals; "exec", Commands finish ])
      ([ Literal (name ^ " "); Argument "name" ]
       @ header
       @ [ Literal " {\n"; Argument "vars"; Argument "exec"; Literal "\n}" ])
  in
  let fn =
    definition
      "function"
      functions
      "Parameters are positional. Initialize each local before reading it and end with \
       return. Reading an absent bgp_med can fail at runtime."
      [ "args", Parameters; "return", Enum [ program.scalar ] ]
      [ Literal "("; Argument "args"; Literal ") -> "; Argument "return" ]
      Return
  in
  let filter =
    definition
      "filter"
      filters
      "Assignments to bgp_med modify the current route. End with accept or reject. BIRD \
       resolves function names and checks call arity."
      []
      []
      Decision
  in
  ( program
  , [ { id = "root"; forms = [ router; define ] @ tables @ [ device; fn; filter; peer ] }
    ; { id = "bgp"; forms = [ local; neighbor ] @ scalars @ [ wait ] @ channels }
    ; { id = "channel"; forms = [ table_ref; import; export ] }
    ] )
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
      { scope; name = Build.describe r; reason; origin; count = 1 } :: entries, counts
    in
    let count reason =
      let key = reason ^ " in " ^ origin.path in
      let increment = function
        | None -> Some (1, origin, reason)
        | Some (n, first, reason) -> Some (n + 1, first, reason)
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
      | "bool" | "expr" | "conf_expr" | "ipa" | "text" ->
        exclude "bgp" "outside supported scalar alternatives"
      | "bgp_channel_item" | "channel_item_" | "imexport" ->
        exclude "channel" "outside recipe"
      | _ -> count "internal grammar")
  in
  let entries, counts = List.fold_left add ([], Counts.empty) build.rules in
  let summaries =
    Counts.bindings counts
    |> List.map (fun (name, (count, origin, reason)) ->
      { scope = "root"; name; reason; count; origin })
  in
  List.rev_append entries summaries
;;
