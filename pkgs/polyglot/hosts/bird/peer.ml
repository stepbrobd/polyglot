open Polyglot
open Polyglot_bison
open Schema

(* The local options are independent writes. The address and trailing options
   on a neighbor share one declaration, including address-free overrides. *)
let derive source build (evidence : Evidence.t) ~manual ~integer =
  let rule = Build.rule build in
  let keyword = Build.keyword build in
  let statement tail = "bgp_proto " ^ tail ^ " ';'" in
  let addresses =
    rule "ipa_scope" "" ~action:"$$ = NULL;" :: Evidence.addresses build evidence
  in
  let options lhs =
    let field token =
      let rule = Build.find build lhs (lhs ^ " " ^ token ^ " expr") in
      let kind, origins = Scalars.number build ~integer rule 3 in
      let assigns = Option.map snd (Scalars.destination build rule) in
      if assigns = None
      then Source.fail "stale BIRD action for %s" (Grammar.describe rule);
      (kind, assigns), rule.origin :: origins
    in
    let port, a = field "PORT" in
    let asn, b = field "AS" in
    port, asn, Build.plain build lhs "" :: (a @ b)
  in
  let local =
    let local, spelling = keyword "LOCAL" in
    let port, asn, trailing = options "bgp_loc_opts" in
    let fields = [ Build.plain build "bgp_proto" (statement "LOCAL bgp_loc_opts") ] in
    let field name (kind, assigns) body origins =
      form
        ?assigns
        ~cardinality:Many
        ~origins:(origins @ trailing @ (spelling :: evidence.word))
        ~docs:(manual "bgp-local")
        ("local-" ^ name)
        [ "value", kind ]
        [ Literal (local ^ body ^ " "); Argument "value"; Literal ";" ]
    in
    let number token write =
      let word, origin = keyword token in
      field (String.lowercase_ascii token) write (" " ^ word) (origin :: fields)
    in
    let address =
      rule
        "bgp_proto"
        (statement "LOCAL ipa ipa_scope bgp_loc_opts")
        ~action:
          {|BGP_CFG->local_ip = $3;
     if ($4) BGP_CFG->iface = $4;|}
    in
    [ field "address" (Schema.address (), Some "local_ip") "" (address :: addresses)
    ; number "PORT" port
    ; number "AS" asn
    ]
  in
  let neighbor =
    let spelling, origin = keyword "NEIGHBOR" in
    let (port, _), (asn, _), trailing = options "bgp_nbr_opts" in
    let make token kind =
      let word, spelling = keyword token in
      ( (String.lowercase_ascii token, Schema.optional ~prefix:(" " ^ word ^ " ") kind)
      , spelling )
    in
    let asn, as_word = make "AS" asn in
    let port, port_word = make "PORT" port in
    let peer_type token =
      let word, spelling = keyword token in
      let action = "BGP_CFG->peer_type = BGP_PT_" ^ token ^ ";" in
      word, [ spelling; rule "bgp_nbr_opts" ("bgp_nbr_opts " ^ token) ~action ]
    in
    let modes, origins = List.split (List.map peer_type [ "INTERNAL"; "EXTERNAL" ]) in
    let address =
      rule
        "bgp_proto"
        (statement "NEIGHBOR ipa ipa_scope bgp_nbr_opts")
        ~action:
          {|if (ipa_nonzero(BGP_CFG->remote_ip) || BGP_CFG->remote_range)
       cf_error("Only one neighbor per BGP instance is allowed");
     BGP_CFG->remote_ip = $3;
     if ($4) BGP_CFG->iface = $4;|}
    in
    let args =
      [ "address", Schema.optional ~prefix:" " (Schema.address ())
      ; port
      ; asn
      ; "peer-type", Schema.optional ~prefix:" " (Enum modes)
      ]
    in
    let origins =
      [ address
      ; Build.plain build "bgp_proto" (statement "NEIGHBOR bgp_nbr_opts")
      ; origin
      ; as_word
      ; port_word
      ]
      @ trailing
      @ addresses
      @ evidence.word
      @ Evidence.nonzero source
      @ List.concat origins
    in
    form
      ~docs:(manual "bgp-neighbor")
      ~origins
      ~review:
        "A parent may supply the address. Specify an address at most once in the copy \
         chain."
      "neighbor"
      args
      ((Literal spelling :: List.map (fun (key, _) -> Argument key) args)
       @ [ Literal ";" ])
  in
  local @ [ neighbor ]
;;
