open Polyglot
open Schema

let series scope = Series { scope; separator = " "; terminator = ";" }
let list = series "match"
let word = "[^ \t\r\n{};/\"!#]+"
let astring = Escaped (Some word)
let quoted = Escaped None

let networks source parser =
  let address =
    C_source.require
      parser
      "token_addr"
      [ "(flags & CFG_ADDR_V4PREFIXOK) != 0"
      ; "for (i = 0; i < 3; i++)"
      ; "strlcat(buf, \".0\", sizeof(buf))"
      ; "return ISC_R_IPV4PREFIX;"
      ; "strlen(s) <= 127U"
      ; "isc_netscope_pton("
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
  let aligned =
    C_source.require
      (C_source.read source "lib/isc/netaddr.c")
      "isc_netaddr_prefixok"
      [ "nbytes = prefixlen / 8;"
      ; "nbits = prefixlen % 8;"
      ; "(p[nbytes] & (0xff >> nbits)) != 0U"
      ; "memcmp(p + nbytes, zeros, ipbytes - nbytes) != 0"
      ]
  in
  let zone =
    C_source.require
      (C_source.read source "lib/isc/netscope.c")
      "isc_netscope_pton"
      [ "IN6_IS_ADDR_LINKLOCAL(in6)"
      ; "if_nametoindex("
      ; "strtoull(scopename, &ep, 10)"
      ; "zone = (uint32_t)(llz & 0xffffffffUL);"
      ; "if (zone != llz)"
      ]
  in
  let common = [ prefix; address; aligned; zone ] in
  let dns64 =
    lazy
      (C_source.require
         (C_source.read source "lib/isccfg/check.c")
         "check_dns64"
         [ "if (na.family != AF_INET6)"; {|"must be IPv6"|} ])
  in
  function
  | "dns64" ->
    Schema.address ~family:V6 ~prefix:Full ~zone:true (), Lazy.force dns64 :: common
  | _ -> Schema.address ~prefix:Compact ~zone:true (), common
;;

(* address lookahead distinguishes a network from an unquoted ACL name *)
let scopes ~docs ~parser ~network =
  let origin = C_source.origin parser in
  let branch =
    C_source.require
      parser
      "parse_addrmatchelt"
      [ "cfg_lookingat_netaddr("
      ; "CFG_ADDR_V4OK | CFG_ADDR_V4PREFIXOK |"
      ; "cfg_parse_netprefix(pctx, NULL, ret)"
      ]
  in
  let lookahead =
    C_source.require
      parser
      "cfg_lookingat_netaddr"
      [ "token_addr(pctx, flags, &na_dummy)"
      ; "result == ISC_R_SUCCESS || result == ISC_R_IPV4PREFIX"
      ]
  in
  let network, evidence = network "network" in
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
            ~extra:(lookahead :: evidence)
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
