open Printf

type scope =
  | Options
  | Primary_zone

type clause =
  | Port of int
  | Recursion of bool
  | Check_mx of string
  | Empty_zone of string
  | Names of string * string
  | Zone_names of string

type case =
  { scope : scope
  ; input : clause list
  ; expected : (clause list, string) result
  }

let scope_id = function
  | Options -> "options"
  | Primary_zone -> "zone.primary"
;;

let statement = function
  | Port n -> sprintf "port %d;" n
  | Recursion on -> sprintf "recursion %s;" (if on then "yes" else "no")
  | Check_mx policy -> sprintf "check-mx %s;" policy
  | Empty_zone word -> sprintf "disable-empty-zone %S;" word
  | Names (kind, policy) -> sprintf "check-names %s %s;" kind policy
  | Zone_names policy -> sprintf "check-names %s;" policy
;;

let body xs = String.concat "\n" (List.map statement xs)

let accept ?(scope = Options) ?normalized input =
  { scope; input; expected = Ok (Option.value ~default:input normalized) }
;;

let reject ?(scope = Options) reason input = { scope; input; expected = Error reason }
let warn = Names ("response", "warn")
let fail = Names ("response", "fail")
let primary = Names ("primary", "warn")
let master = Names ("master", "warn")
let ignore_response = Names ("response", "ignore")
let response = accept [ warn; fail ]

let duplicate =
  reject "'check-names primary' duplicated" [ primary; Names ("primary", "fail") ]
;;

let incompatible = reject "cannot take both 'primary' and 'master'"
let conflict = incompatible [ master; primary ]
let repeated = accept [ Empty_zone "a.example"; Empty_zone "a.example" ]
let zone = accept ~scope:Primary_zone [ Zone_names "warn" ]
let port = accept [ Port 65534 ]

let globals =
  [ accept [ Port 0 ]
  ; port
  ; reject "port '65535' out of range" [ Port 65535 ]
  ; reject "port '65536' out of range" [ Port 65536 ]
  ; response
  ; accept [ fail; warn ]
  ; accept [ warn; warn ]
  ; duplicate
  ; conflict
  ; incompatible [ master; Names ("primary", "fail") ]
  ; reject
      "cannot take both 'secondary' and 'slave'"
      [ Names ("secondary", "warn"); Names ("slave", "warn") ]
  ; accept [ master ]
  ; accept [ primary; ignore_response ]
  ; accept [ ignore_response; primary ]
  ; accept
      ~normalized:[ primary; ignore_response; Recursion false ]
      [ primary; Recursion false; ignore_response ]
  ; accept [ primary; ignore_response; Recursion false ]
  ; reject "'recursion' redefined" [ Recursion false; Recursion false ]
  ; repeated
  ]
;;

let scopes =
  let wrong_zone = reject ~scope:Primary_zone "'primary' unexpected" in
  let policies = [ Zone_names "warn"; Zone_names "fail" ] in
  [ accept [ primary ]
  ; wrong_zone [ primary ]
  ; accept [ primary; ignore_response ]
  ; wrong_zone [ primary; ignore_response ]
  ; reject "'warn' unexpected" zone.input
  ; zone
  ; reject "'warn' unexpected" policies
  ; reject ~scope:Primary_zone "'check-names' redefined" policies
  ]
;;

let renders =
  let a = Empty_zone "a.example"
  and b = Empty_zone "b.example" in
  let mx = Check_mx "warn"
  and no = Recursion false in
  [ "merged", accept ~normalized:[ b; a; no; mx ] [ mx; b; a; no ]
  ; ( "aliases"
    , accept
        ~normalized:[ Port 0; master; ignore_response; Recursion true ]
        [ master; ignore_response; Port 0; Recursion true ] )
  ; "response", response
  ; "repeated", repeated
  ; "duplicate", duplicate
  ; "conflict", conflict
  ; "zone", zone
  ; "port", port
  ]
;;

let invalid =
  [ Options, [ Port 65536 ]
  ; Options, [ Check_mx "other" ]
  ; Options, [ Empty_zone "a.example\\" ]
  ; Options, [ Recursion false; Recursion false ]
  ; Options, [ Zone_names "warn" ]
  ; Primary_zone, [ primary ]
  ; Primary_zone, [ Zone_names "warn"; Zone_names "fail" ]
  ]
;;

let mutations = [ [ warn ]; [ fail; warn ] ]

let values scope input =
  let scope = scope_id scope in
  let item clause =
    let form name args =
      `Assoc [ "form", `String (scope ^ "." ^ name); "args", `Assoc args ]
    in
    let scalar name value = form name [ "value", value ] in
    match clause with
    | Port port -> scalar "port" (`Int port)
    | Recursion on -> scalar "recursion" (`Bool on)
    | Check_mx policy -> scalar "check-mx" (`String policy)
    | Empty_zone word -> scalar "disable-empty-zone" (`String word)
    | Names (kind, policy) ->
      form "check-names" [ "class", `String kind; "policy", `String policy ]
    | Zone_names policy -> scalar "check-names" (`String policy)
  in
  `Assoc [ "scope", `String scope; "items", `List (List.map item input) ]
;;

let staff file =
  let item id args = `Assoc [ "form", `String id; "args", `Assoc args ] in
  let value id v = item id [ "value", v ] in
  let network ip = value "match.network" (`String ip) in
  let acl =
    item
      "named.acl"
      [ "name", `String "branch"
      ; ( "value"
        , `List
            [ value "match.negate" (network "192.0.2.9")
            ; network "192.0.2.0/24"
            ; network "2001:db8::/32"
            ] )
      ]
  in
  let rate = value "options.rate-limit.responses-per-second" (`Int 10) in
  let options =
    value
      "named.options"
      (`List
          [ value "options.rate-limit" (`List [ rate ])
          ; value "options.recursion" (`Bool false)
          ])
  in
  let clients =
    value "view.match-clients" (`List [ value "match.acl" (`String "branch") ])
  in
  let zone =
    item
      "view.zone-primary"
      [ "name", `String "example.test"
      ; "body", `List [ value "zone.primary.file" (`String file) ]
      ]
  in
  let view =
    item "named.view" [ "name", `String "staff"; "body", `List [ clients; zone ] ]
  in
  `Assoc [ "scope", `String "named"; "items", `List [ acl; options; view ] ]
;;
