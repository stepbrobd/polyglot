open Polyglot
open Schema

(* The local options are independent writes. The address and trailing options
   on a neighbor share one declaration, including address-free overrides. *)
let derive source build (evidence : Evidence.t) ~manual =
  let rule = Build.rule build in
  let keyword = Build.keyword build in
  let statement tail = "bgp_proto " ^ tail ^ " ';'" in
  let addresses =
    rule "ipa_scope" "" ~action:"$$ = NULL;" :: Evidence.addresses build evidence
  in
  let integer ranges = Integer_expr { ranges; max_length = evidence.max_length } in
  let numbers = Scalars.expression build evidence in
  let port = integer [ 1L, 65535L ] in
  let asn = integer Scalars.uint32 in
  let options lhs side =
    let prefix = "BGP_CFG->" ^ side ^ "_" in
    let field token action =
      rule lhs (lhs ^ " " ^ token ^ " expr") ~action:(prefix ^ action)
    in
    [ Build.plain build lhs ""
    ; field
        "PORT"
        {|port = $3; if (($3<1) || ($3>65535)) cf_error("Invalid port number");|}
    ; field "AS" "as = $3;"
    ]
  in
  let local =
    let local, spelling = keyword "LOCAL" in
    let trailing = options "bgp_loc_opts" "local" in
    let fields =
      Build.plain build "bgp_proto" (statement "LOCAL bgp_loc_opts") :: numbers
    in
    let field name assigns kind body origins =
      form
        ~assigns
        ~cardinality:Many
        ~origins:(origins @ trailing @ (spelling :: evidence.word))
        ~docs:(manual "bgp-local")
        ("local-" ^ name)
        [ "value", kind ]
        [ Literal (local ^ body ^ " "); Argument "value"; Literal ";" ]
    in
    let number token kind =
      let word, origin = keyword token in
      let slot = String.lowercase_ascii token in
      field slot ("local_" ^ slot) kind (" " ^ word) (origin :: fields)
    in
    let address =
      rule
        "bgp_proto"
        (statement "LOCAL ipa ipa_scope bgp_loc_opts")
        ~action:
          {|BGP_CFG->local_ip = $3;
     if ($4) BGP_CFG->iface = $4;|}
    in
    [ field "address" "local_ip" Ip "" (address :: addresses)
    ; number "PORT" port
    ; number "AS" asn
    ]
  in
  let neighbor =
    let spelling, origin = keyword "NEIGHBOR" in
    let trailing = options "bgp_nbr_opts" "remote" in
    let make token kind =
      let word, spelling = keyword token in
      ( ( String.lowercase_ascii token
        , Optional_arg { prefix = " " ^ word ^ " "; item = kind } )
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
      [ "address", Optional_arg { prefix = " "; item = Ip }
      ; port
      ; asn
      ; "peer-type", Optional_arg { prefix = " "; item = Enum modes }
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
      @ numbers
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
