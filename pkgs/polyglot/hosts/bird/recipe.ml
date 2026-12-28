open Polyglot
open Polyglot_bison
open Schema

let uint32 = Integer Scalars.uint32

let bgp_rule build ?action tail =
  Build.rule build ?action "bgp_proto" ("bgp_proto " ^ tail ^ " ';'")
;;

let error_wait_time build directives =
  let select (d : Directive.t) =
    match d.tokens, d.body with
    | ( [ "ERROR"; "WAIT"; "TIME" ]
      , [ (lo, Child "expr")
        ; (_, Punctuation ',')
        ; (hi, Child "expr")
        ; (_, Punctuation ';')
        ] ) -> Some (d, lo, hi)
    | _ -> None
  in
  let d, lo, hi =
    List.filter_map select directives |> Build.unique "bgp_proto ERROR WAIT TIME"
  in
  let action =
    Printf.sprintf
      "BGP_CFG->error_delay_time_min = $%d; BGP_CFG->error_delay_time_max = $%d;"
      lo
      hi
  in
  Build.check build ~action d.branch.rule;
  d, lo, hi
;;

let program ~bgp =
  let infix symbol nonzero =
    { emit =
        [ Literal "("; Argument "left"; Literal symbol; Argument "right"; Literal ")" ]
    ; nonzero
    }
  in
  let parameter = [ Argument "type"; Literal " "; Argument "name" ] in
  { scalar = "int"
  ; minimum = 0L
  ; maximum = 4294967295L
  ; operators = [ "plus", infix " + " false; "divide", infix " / " true ]
  ; attributes = (if bgp then [ "bgp_med", { optional = true; writable = true } ] else [])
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

let project source build docs (evidence : Evidence.t) grammar =
  let manual = Manual.lookup docs in
  let identifier = Schema.identifier () in
  let bgp = Build.has_bgp build.Build.rules in
  let program = program ~bgp in
  let rule = Build.rule build in
  let keyword = Build.keyword build in
  let integer = Scalars.integer_expression build evidence in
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
  let bgp_fields allowed =
    let bgp = bgp_rule build in
    ignore (bgp "HOLD TIME expr");
    ignore (bgp "PASSIVE bool" ~action:"BGP_CFG->passive = $3;");
    let directives = Scalars.directives build in
    let scalars = Scalars.derive source build evidence docs ~integer directives in
    let flags = Scalars.flags build evidence docs scalars directives in
    let wait =
      let d, lo, hi = error_wait_time build directives in
      let slots = [ lo, "lower"; hi, "upper" ] in
      let bounds, origins =
        List.map
          (fun (slot, name) ->
             let kind, at = Scalars.number source build ~integer d.branch.rule slot in
             (name, kind), at)
          slots
        |> List.split
      in
      let spellings = List.map (fun t -> snd (keyword t)) d.tokens in
      let review =
        Printf.sprintf
          "The action assigns slot %d to error_delay_time_min and slot %d to \
           error_delay_time_max."
          lo
          hi
      in
      form
        ~review
        ~docs:(manual "bgp-error-wait-time")
        ~origins:
          ((d.branch.rule.origin :: List.concat origins) @ spellings @ evidence.word)
        "error-wait-time"
        bounds
        (Directive.pieces build d ~name:(fun slot _ -> List.assoc slot slots))
    in
    let session = Peer.derive source build evidence ~manual ~integer in
    let disabled =
      let spelling, word = keyword "DISABLED" in
      let kind, switches = Scalars.switch build in
      let action =
        rule "proto_item" "DISABLED bool" ~action:"this_proto->disabled = $2;"
      in
      form
        ~docs:(manual "proto-disabled")
        ~assigns:"disabled"
        ~cardinality:Many
        ~origins:
          ([ Build.plain build "bgp_proto" "bgp_proto proto_item ';'"; action; word ]
           @ switches
           @ evidence.word)
        "disabled"
        [ "value", kind ]
        [ Literal (spelling ^ " "); Argument "value"; Literal ";" ]
    in
    let channel (name, tokens, afi, scope, mapping) =
      let args, body = Families.bgp_body scope in
      make
        name
        "bgp-channel-config"
        tokens
        ([ Build.plain build "bgp_proto" "bgp_proto bgp_proto_channel ';'"
         ; Build.plain
             build
             "bgp_proto_channel"
             "bgp_channel_start bgp_channel_opt_list bgp_channel_end"
         ; rule "bgp_channel_start" "bgp_afi"
         ; afi
         ; rule "bgp_channel_opt_list" "'{' bgp_channel_opts '}'"
         ; rule "bgp_channel_opts" ""
         ; rule "bgp_channel_opts" "bgp_channel_opts bgp_channel_item ';'"
         ; rule "bgp_channel_end" ""
         ; Build.plain build "bgp_channel_item" "channel_item"
         ]
         @ mapping)
        args
        body
    in
    let channels = List.map channel (Families.channels source build allowed) in
    session @ [ disabled ] @ scalars @ flags @ [ wait ] @ channels
  in
  let root =
    [ rule "config" "conf_entries END"
    ; rule "conf_entries" ""
    ; rule "conf_entries" "conf_entries conf"
    ]
  in
  let declarations =
    form
      ~origins:root
      ~cardinality:Many
      ~review:
        "One tree per BIRD declaration, in order. The host checks symbol classes, parser \
         actions and context."
      "declarations"
      [ "value", Syntax "conf" ]
      [ Argument "value" ]
  in
  let networks = Registration.networks source build in
  let table_profile = Families.table_profiles build networks in
  let table_name, auxiliary, lookup = Families.table_symbols source build evidence in
  let table (name, tokens, origins) =
    let symbol, declaration = table_name tokens in
    let id, evidence_mask = table_profile tokens in
    make
      ~identity:"name"
      ~cardinality:Many
      ~review:
        "Specify the channel table explicitly when several tables have the same type."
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
       ; Build.plain build "table_opt_list" "'{' table_opts '}'"
       ; Build.plain build "table_opts" ""
       ; Build.plain build "table_opts" "table_opts table_opt ';'"
       ]
       @ declaration
       @ evidence_mask
       @ origins
       @ evidence.bounds
       @ root)
      [ "name", symbol; "value", Block id ]
      [ Argument "name"; Literal " {\n"; Argument "value"; Literal "\n};" ]
  in
  let tables = List.map table (Families.tables build) in
  let targets = List.map (fun (t : form) -> "root." ^ t.name) tables in
  let reference = Symbol targets in
  let lookup = lookup @ evidence.bounds in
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
  let path = Lexeme "[^\"\n]+" in
  let include_file =
    let lexer = Evidence.lexer_excerpt evidence.lexer in
    let origins =
      [ lexer
          {|^{WHITE}*include{WHITE}*\" {
  if (!ifs->depth)
    cf_error("Include not allowed in CLI");

  BEGIN(INCLUDE);
}

<INCLUDE>[^"\n]+["]{WHITE}*; {
  char *start, *end;

  start = yytext;

  end = strchr(start, '"');
  *end = 0;

  if (start == end)
    cf_error("Include with empty argument");

  cf_include(start, end-start);

  BEGIN(INITIAL);
}|}
      ; lexer {|sprintf(patt, "%s/%s", dirname(dir), arg);|}
      ]
    in
    form
      ~cardinality:Many
      ~docs:(manual "opt-include")
      ~origins
      ~review:
        "Include at this position on its own line. Relative paths start at the including \
         file. Included declarations may change the peer set."
      "include"
      [ "value", path ]
      [ Literal "include \""; Argument "value"; Literal "\";" ]
  in
  let fragment =
    let token =
      form
        ~origins:include_file.origins
        "token"
        [ "value", Terminals.fragment grammar ]
        [ Argument "value" ]
    in
    { id = "fragment"
    ; forms =
        [ token; { declarations with name = "declaration"; cardinality = Optional } ]
    }
  in
  let splice =
    let tokens = Series { scope = fragment.id; separator = " "; terminator = "" } in
    form
      ~origins:include_file.origins
      ~docs:(manual "opt-include")
      ~cardinality:Many
      ~review:
        "Place individual tokens and declaration trees before and after the included \
         file. BIRD parses the combined stream."
      "splice"
      [ "before", optional ~suffix:"\n" tokens
      ; "file", path
      ; "after", optional ~prefix:"\n" tokens
      ]
      [ Argument "before"
      ; Literal "include \""
      ; Argument "file"
      ; Literal "\";"
      ; Argument "after"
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
      (Schema.address ~family:V4 ())
  in
  let devices, peers, protocols, bodies, registration =
    Headers.derive source build evidence ~manual:docs ~root
  in
  let allowed = Registration.channels source networks in
  let body =
    Protocols.body
      source
      build
      evidence
      ~integer
      ~table:(reference, lookup)
      ~channels:(fun word -> allowed (registration word))
  in
  let protocol (h : Protocols.t) =
    let id = h.id in
    let statements, extra =
      Language.statements
        ~docs:(Manual.protocol docs (List.hd h.words))
        grammar
        h.sequence
    in
    let fields =
      if id = "bgp" then bgp_fields (allowed (registration "bgp")) else body h
    in
    { id; forms = fields @ [ statements ] }, extra
  in
  let bodies, extra = List.split (List.map protocol bodies) in
  let named = List.partition (fun (f : form) -> Option.is_some f.identity) in
  let devices, device_defaults = named devices in
  let peers, peer_defaults = named peers in
  let read = Scalars.operands source build evidence ~integer ~table:(reference, lookup) in
  let durations, read = Duration.derive source build ~integer read in
  let globals = Globals.derive source build evidence ~read ~manual:docs ~root ~grammar in
  let tables_body, table_rules =
    Channels.tables source build evidence read docs grammar auxiliary
  in
  let policy, read = Channels.policies build evidence read in
  let channel prefix ids =
    let statements, extra = Language.statements grammar (prefix ^ "channel_opts") in
    let scope id =
      let fields =
        Channels.fields
          build
          evidence
          ~read
          ~manual:docs
          ~flow:(id = "bgp.flow")
          (prefix ^ "channel_item")
      in
      let fields =
        if prefix = ""
        then fields
        else List.map (Channels.import_table source build) fields
      in
      { id; forms = fields @ [ statements ] }
    in
    List.map scope ids, extra
  in
  let common, common_rules = channel "" [ "channel" ] in
  let specific, bgp_rules =
    if bgp then channel "bgp_" [ "bgp.channel"; "bgp.flow" ] else [], []
  in
  if bgp then Channels.check_peer_access build;
  let grammar =
    { grammar with
      rules = grammar.rules @ table_rules @ common_rules @ bgp_rules @ List.concat extra
    }
  in
  let syntax, functions, filters = Functions.read source build ~evidence ~manual in
  let constant, function_syntax, filter_syntax, helpers =
    Declarations.derive build evidence syntax ~manual ~root
  in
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
      ("Parameters are positional. Initialize each local before reading it and end with \
        return."
       ^ if bgp then " Reading an absent bgp_med can fail at runtime." else "")
      [ "args", Parameters; "return", Enum [ program.scalar ] ]
      [ Literal "("; Argument "args"; Literal ") -> "; Argument "return" ]
      Return
  in
  let filter =
    definition
      "filter"
      filters
      ((if bgp then "Assignments to bgp_med modify the current route. " else "")
       ^ "End with accept or reject. BIRD resolves function names and checks call arity."
      )
      []
      []
      Decision
  in
  ( grammar
  , program
  , [ { id = "root"
      ; forms =
          [ include_file; router; define; constant ]
          @ globals
          @ [ declarations; splice ]
          @ tables
          @ devices
          @ [ fn; function_syntax; filter; filter_syntax ]
          @ protocols
          @ peers
          @ device_defaults
          @ peer_defaults
      }
    ; fragment
    ; policy
    ]
    @ helpers
    @ durations
    @ tables_body
    @ common
    @ specific
    @ bodies )
;;
