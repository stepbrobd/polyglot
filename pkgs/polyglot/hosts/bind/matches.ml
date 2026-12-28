open Polyglot
open Schema

let series scope = Series { scope; separator = " "; terminator = ";" }
let list = series "match"
let word = "[^ \t\r\n{};/\"!#]+"
let astring = Escaped (Some word)
let quoted = Escaped None
let network = Schema.address ~prefix:Compact ~zone:true ()

(* The configured list descriptor ends at a handwritten element parser.
   Its branches choose an address, a name, a key, a nested list or negation. *)
let scopes ~docs ~parser =
  let origin = C_source.origin parser in
  let branch = origin "parse_addrmatchelt" in
  let address =
    C_source.require
      parser
      "token_addr"
      [ "(flags & CFG_ADDR_V4PREFIXOK) != 0"
      ; "for (i = 0; i < 3; i++)"
      ; "strlcat(buf, \".0\", sizeof(buf))"
      ; "return ISC_R_IPV4PREFIX;"
      ]
  in
  let prefix =
    C_source.require
      parser
      "cfg_parse_netprefix"
      [ "CFG_ADDR_V4OK | CFG_ADDR_V4PREFIXOK | CFG_ADDR_V6OK"
      ; "expectprefix = (result == ISC_R_IPV4PREFIX);"
      ; "if (expectprefix)"
      ; "isc_netaddr_prefixok(&netaddr, prefixlen)"
      ]
  in
  let series = origin "cfg_parse_bracketed_list" in
  let strings id reader kind =
    { id
    ; forms =
        [ form
            ~origins:[ series; origin reader ]
            "text"
            [ "value", kind ]
            [ Argument "value" ]
        ]
    }
  in
  let docs = Option.map (fun d -> { d with relation = Enclosing }) (docs "acl") in
  let tag ?(extra = []) name kind prefix suffix review =
    form
      ?docs
      ~review
      ~origins:(branch :: series :: extra)
      name
      [ "value", kind ]
      [ Literal prefix; Argument "value"; Literal suffix ]
  in
  [ { id = "match"
    ; forms =
        [ tag
            ~extra:[ origin "cfg_lookingat_netaddr"; address; prefix ]
            "network"
            network
            ""
            ""
            "Match this IP address or network prefix."
        ; tag
            ~extra:[ origin "cfg_parse_astring" ]
            "acl"
            astring
            ""
            ""
            "Match a named or built-in ACL."
        ; tag "key" astring "key " "" "Match the name of the signing key."
        ; tag "group" list "{ " " }" "Match an ordered group of address match elements."
        ; tag
            ~extra:[ origin "print_negated" ]
            "negate"
            (Variant "match")
            "!"
            ""
            "Negate the matching element."
        ]
    }
  ; strings "strings" "cfg_parse_astring" astring
  ; strings "quoted" "cfg_parse_qstring" quoted
  ]
;;
