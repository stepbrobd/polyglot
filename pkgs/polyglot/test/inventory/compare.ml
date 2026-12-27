open Polyglot
open Alcotest

let ok = function
  | Ok x -> x
  | Error msg -> fail msg
;;

let field name value = Json.get "report" (Json.fields "report" value) name

let names name v =
  List.map (fun x -> field "name" x |> Json.string "name") (Json.list name (field name v))
;;

let inventory ?(host = "bind") entries =
  Inventory.make ~host ~version:"1" ~features:[ "options" ] entries
;;

let clause ?(line = 1) name flags =
  Inventory.entry
    ~kind:"clause"
    ~scope:"options"
    name
    ~origins:[ Schema.origin "doc/misc/options" line ]
    flags
;;

let compare_entries () =
  let old =
    inventory
      [ clause "port" [ "codec", `String "uint32" ]
      ; clause "recursion" []
      ; clause "forward" [ "enum", `List [ `String "first"; `String "only" ] ]
      ; clause "dnsrps-enable" []
      ]
  in
  let current =
    inventory
      [ clause "forward" [ "enum", `List [ `String "only"; `String "first" ] ]
      ; clause "recursion" []
      ; clause ~line:2 "port" [ "codec", `String "uint32" ]
      ; clause "dnstap-identity" []
      ]
  in
  let report = ok (Inventory.diff old current) in
  check (list string) "added" [ "dnstap-identity" ] (names "added" report);
  check (list string) "removed" [ "dnsrps-enable" ] (names "removed" report);
  check (list string) "changed" [ "forward" ] (names "changed" report);
  check int "relocated" 1 (Json.int "relocated" (field "relocated" report));
  check int "same" 1 (Json.int "unchanged" (field "unchanged" report))
;;

let links () =
  let form name anchor text version =
    Inventory.entry
      ~kind:"form"
      ~scope:"options"
      name
      [ "docs", `Assoc [ "text", `String text; "anchor", `String anchor ]
      ; "args", `Int version
      ]
  in
  let build anchor text version =
    inventory
      [ form "port" anchor "Port" 0
      ; form "query" anchor text 0
      ; form "forward" anchor "Policy" version
      ; clause "other" [ "docs", `Assoc [ "anchor", `String anchor ] ]
      ]
  in
  let report = ok (Inventory.diff (build "v1" "Query" 0) (build "v2" "Query?" 1)) in
  check (list string) "links" [ "port" ] (names "links" report);
  check (list string) "meaning" [ "other"; "forward"; "query" ] (names "changed" report)
;;

let round_trip () =
  let pair = [ "codec", `String "boolean"; "flags", `List [] ] in
  let build facts = inventory [ clause "recursion" [ "descriptor", `Assoc facts ] ] in
  let doc = Inventory.encode (build pair) in
  let decoded = ok (Inventory.decode doc) in
  check string "stable" (Json.encode doc) (Json.encode (Inventory.encode decoded));
  let report = ok (Inventory.diff decoded (build (List.rev pair))) in
  check (list string) "object order" [] (names "changed" report)
;;

let invalid () =
  let row = clause "port" [] in
  let reject f = check bool "rejected" true (Result.is_error (Source.protect f)) in
  reject (fun () -> inventory [ row; row ]);
  reject (fun () -> clause ~line:0 "port" []);
  reject (fun () ->
    clause "port" [ "descriptor", `Assoc [ "type", `Null; "type", `Null ] ]);
  check
    bool
    "host"
    true
    (Result.is_error (Inventory.diff (inventory []) (inventory ~host:"bird" [])));
  let doc = Inventory.encode (inventory [ row ]) |> Json.fields "doc" in
  let unknown = `Assoc (("inventory", `Int 9) :: List.remove_assoc "inventory" doc) in
  check bool "version" true (Result.is_error (Inventory.decode unknown))
;;

let () =
  run
    "inventory"
    [ ( "evidence"
      , [ test_case "same name, changed facts" `Quick compare_entries
        ; test_case "manual links only" `Quick links
        ; test_case "canonical transport" `Quick round_trip
        ; test_case "malformed or incompatible" `Quick invalid
        ] )
    ]
;;
