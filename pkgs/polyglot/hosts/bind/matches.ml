open Polyglot
open Schema

let series scope = Series { scope; separator = " "; terminator = ";" }
let list = series "match"
let quoted = Quoted { allow_backslash = false; nonempty = false }

(* The configured list descriptor ends at a handwritten element parser.
   Its branches choose an address, a name, a key, a nested list or negation. *)
let scopes source ~docs =
  let path = "lib/isccfg/parser.c" in
  let lines = Source.read source path |> String.split_on_char '\n' |> Array.of_list in
  let origin name = fst (Port.section path lines name) in
  let branch = origin "parse_addrmatchelt" in
  let series = origin "cfg_parse_bracketed_list" in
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
            Network
            ""
            ""
            "Match this IP address or network prefix."
        ; tag
            ~extra:[ origin "cfg_parse_astring" ]
            "acl"
            Word
            "\""
            "\""
            "Match a named or built-in ACL."
        ; tag "key" quoted "key " "" "Match the name of the signing key."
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
  ; { id = "strings"
    ; forms =
        [ form
            ~origins:[ series; origin "cfg_parse_qstring" ]
            "text"
            [ "value", quoted ]
            [ Argument "value" ]
        ]
    }
  ]
;;
