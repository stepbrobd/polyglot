open Polyglot
open Schema

let series scope = Series { scope; separator = " "; terminator = ";" }
let list = series "match"
let word = "[^ \t\r\n{};/\"!#]+"
let astring = Escaped (Some word)
let quoted = Escaped None

(* The configured list descriptor ends at a handwritten element parser.
   Its branches choose an address, a name, a key, a nested list or negation. *)
let scopes ~docs ~parser =
  let origin = C_source.origin parser in
  let branch = origin "parse_addrmatchelt" in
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
            ~extra:[ origin "cfg_lookingat_netaddr"; origin "cfg_parse_netprefix" ]
            "network"
            (Schema.address ~prefix:true ~zone:true ())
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
