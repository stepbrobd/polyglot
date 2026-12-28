open Polyglot
open Schema
module Index = Polyglot_docs.Index

let ok = function
  | Ok x -> x
  | Error msg -> Alcotest.fail msg
;;

let field name v = Json.get "report" (Json.fields "report" v) name
let strings xs = `List (List.map (fun x -> `String x) xs)
let expect label a b = Alcotest.(check string) label (Json.encode a) (Json.encode b)
let origins = [ origin "grammar" 1 ]

let schema language root scopes =
  check
    { language
    ; version = "1"
    ; compiler = "test"
    ; url = None
    ; files = [ "grammar", Source.digest "" ]
    ; root
    ; identifier = None
    ; grammar = None
    ; program = None
    ; resolve = None
    ; scopes
    ; excluded = []
    }
  |> ok
;;

let reports language root scopes =
  let schema = schema language root scopes in
  let plan = ok (Polyglot_nix.Plan.make schema) in
  let report = Index.inventory plan schema in
  let options = field "options" (Index.options plan schema) in
  let trace id =
    let inspected = field "trace" report |> field id in
    let docs = field id options |> field "trace" in
    Json.fields id docs |> List.iter (fun (k, v) -> expect k v (field k inspected));
    inspected
  in
  trace, field "coverage" report
;;

let bind () =
  let scalar name tokens =
    form ~origins name [ "value", Enum tokens ] [ Literal (name ^ " "); Argument "value" ]
  in
  let names =
    form
      ~origins
      ~cardinality:Many
      "check-names"
      [ "class", Enum [ "primary"; "response" ]; "policy", Enum [ "warn"; "fail" ] ]
      [ Literal "check-names "; Argument "class"; Literal " "; Argument "policy" ]
  in
  let scopes =
    [ { id = "named"
      ; forms =
          [ form ~origins "options" [ "value", Block "options" ] [ Argument "value" ] ]
      }
    ; { id = "options"; forms = [ names; scalar "forward" [ "first"; "only" ] ] }
    ; { id = "zone.primary"; forms = [ scalar "check-names" [ "warn"; "fail" ] ] }
    ]
  in
  let trace, counts = reports "bind" "named" scopes in
  let global = trace "options.check-names" in
  expect "two slots" (`String "record") (field "structure" global);
  expect
    "slot count"
    (`Int 3)
    (field "options" counts |> field "typedness" |> field "semantic");
  let zone = trace "zone.primary.check-names" in
  expect "one slot" (`String "leaf") (field "structure" zone);
  expect
    "disconnected scope"
    (`String "missing")
    (field "standalone" zone |> field "status");
  let forward = trace "options.forward" in
  expect
    "standalone"
    (`List [ strings [ "options"; "forward" ] ])
    (field "standalone" forward |> field "paths");
  let service = field "nixos" forward in
  expect "delegated" (`String "delegated") (field "status" service);
  expect "owner" (strings [ "services"; "bind"; "forward" ]) (field "delegated" service);
  expect "no shadow setting" (`List []) (field "paths" service);
  let standalone, _ = reports "bind" "options" scopes in
  expect
    "no service on an options fragment"
    (`String "missing")
    (standalone "options.forward" |> field "nixos" |> field "status");
  let selected, _ = reports "bind" "zone.primary" scopes in
  expect
    "unselected service root"
    (`String "missing")
    (selected "options.forward" |> field "nixos" |> field "status");
  let zone = selected "zone.primary.check-names" in
  expect
    "standalone zone"
    (`String "generated")
    (field "standalone" zone |> field "status");
  expect "no zone binding" (`String "missing") (field "nixos" zone |> field "status")
;;

let missing () =
  let router =
    form
      ~origins
      "router-id"
      [ "value", Schema.address ~family:V4 () ]
      [ Argument "value" ]
  in
  let s = schema "bird" "root" [ { id = "root"; forms = [ router ] } ] in
  match Polyglot_nix.Plan.make s with
  | Error e when String.starts_with ~prefix:"missing BIRD scheduler input" e -> ()
  | _ -> Alcotest.fail "generated a BIRD binding without scheduler inputs"
;;

let alternatives () =
  let router =
    form
      ~origins
      "router-id"
      [ "value", Schema.address ~family:V4 () ]
      [ Argument "value" ]
  in
  let s = schema "sample" "root" [ { id = "root"; forms = [ router ] } ] in
  let plan = ok (Polyglot_nix.Plan.make s) in
  let branch = Inventory.entry ~kind:"production" ~scope:"config" ~origins "router" [] in
  let inspect state =
    let cases = lazy [ Inventory.project branch state ] in
    Index.inventory ~cases plan s |> Index.snapshot |> ok
  in
  let cases = lazy [ Inventory.project branch (Constructor [ "root.removed" ]) ] in
  Alcotest.(check bool)
    "dangling constructor"
    true
    (Result.is_error (Index.snapshot (Index.inventory ~cases plan s)));
  let report = Json.fields "report" (Index.inventory plan s) in
  let malformed files =
    let source =
      `Assoc [ "files", `Assoc (List.map (fun (k, v) -> k, `String v) files) ]
    in
    let snapshot =
      Index.snapshot (`Assoc (("source", source) :: List.remove_assoc "source" report))
    in
    Alcotest.(check bool) "invalid inspection source" true (Result.is_error snapshot)
  in
  malformed [];
  let path, hash = List.hd (data s).files in
  malformed [ path, "bad" ];
  malformed [ "../file", hash; path, hash ];
  let before = inspect (Gap "unknown shape") in
  let after = inspect (Cited [ "root.router-id" ]) in
  let diff = ok (Inventory.diff before after) in
  match Json.list "changed" (field "changed" diff) with
  | [ row ] ->
    let status k = field k row |> field "facts" |> field "projection" |> field "status" in
    expect "unavailable branch" (`String "gap") (status "before");
    expect "citation alone" (`String "cited") (status "after")
  | _ -> Alcotest.fail "expected one changed alternative"
;;

let syntax () =
  let statements name =
    form ~origins "statements" [ "value", Syntax name ] [ Argument "value" ]
  in
  let base = schema "test" "root" [ { id = "root"; forms = [] } ] in
  let dialect ?(name = "entry") tag =
    let grammar =
      { tokens = []
      ; rules = [ name, [ { tag; symbols = []; origin = List.hd origins } ] ]
      }
    in
    check
      { (data base) with
        grammar = Some grammar
      ; scopes = [ { id = "root"; forms = [ statements name ] } ]
      }
    |> ok
  in
  let plan tag = Polyglot_nix.Plan.make (dialect tag) in
  List.iter
    (fun tag ->
       Alcotest.(check bool) "reserved Nix tag" true (Result.is_error (plan tag));
       Alcotest.(check bool)
         "reserved Nix nonterminal"
         true
         (Result.is_error (Polyglot_nix.Plan.make (dialect ~name:tag ""))))
    [ "outPath"; "__toString" ];
  let s = dialect "" in
  let inspected = Index.inventory (ok (plan "")) s in
  let trace = field "trace" inspected |> field "root.statements" in
  expect "tree type" (`String "tree") (field "structure" trace);
  expect
    "renderer"
    (`String "Derivation.render_spec")
    (field "verification" trace |> field "cli");
  expect
    "grammar selection"
    (`String "Pruning.trim_exact")
    (field "verification" trace |> field "grammar");
  ignore (ok (Index.snapshot inspected))
;;

let citations () =
  let primary = origin "grammar" 6
  and word = origin "grammar" 3 in
  let origins = [ primary; word; primary; word ] in
  let f = form ~origins "sample" [] [ Literal "sample" ] in
  assert (f.origins = [ primary; word ])
;;

let keys () =
  let base = data (schema "test" "root" [ { id = "root"; forms = [] } ]) in
  let check_plan arg =
    let f = form ~origins "sample" [ arg, Word ] [ Argument arg ] in
    let schema = check { base with scopes = [ { id = "root"; forms = [ f ] } ] } |> ok in
    Alcotest.(check bool)
      "reserved Nix key"
      true
      (Result.is_error (Polyglot_nix.Plan.make schema))
  in
  List.iter check_plan [ "outPath"; "__toString"; "_module"; "_type" ]
;;

let mixed () =
  let field name kind = form ~origins name [ "value", kind ] [ Argument "value" ] in
  let kind = Or_token { tokens = [ "auto" ]; item = Variant "size" } in
  let schema =
    schema
      "test"
      "root"
      [ { id = "root"; forms = [ field "limit" (optional kind) ] }
      ; { id = "size"; forms = [ field "literal" Word ] }
      ]
  in
  let plan = ok (Polyglot_nix.Plan.make schema) in
  let choice = Polyglot_nix.Plan.find plan "size.literal" in
  assert (choice.inline = None && choice.paths = [ [ "limit"; "value" ] ])
;;

let ordered_payload () =
  let choice name = form ~origins name [ "value", Word ] [ Argument "value" ] in
  let port =
    form
      ~origins
      ~cardinality:Many
      ~assigns:"local_port"
      "local-port"
      [ "value", Variant "port" ]
      [ Argument "value" ]
  in
  let plan =
    schema
      "bird"
      "bgp"
      [ { id = "bgp"; forms = [ port ] }
      ; { id = "port"; forms = [ choice "decimal"; choice "service" ] }
      ]
    |> Polyglot_nix.Plan.make
    |> ok
  in
  let choice = Polyglot_nix.Plan.find plan "port.service" in
  Alcotest.(check (list (list string)))
    "one payload per placement"
    [ [ "local"; "port"; "service" ]; [ "updates"; "*"; "local-port"; "service" ] ]
    choice.paths
;;

let collision () =
  let setting name = form ~origins name [ "value", Word ] [ Argument "value" ] in
  let forms = [ setting "local"; setting "local-as" ] in
  let s = schema "bird" "bgp" [ { id = "bgp"; forms } ] in
  match Polyglot_nix.Plan.make s with
  | Error e when String.starts_with ~prefix:"Nix option collision" e -> ()
  | _ -> Alcotest.fail "local and local.as overlap"
;;

let () =
  Alcotest.run
    "coverage"
    [ ( "paths"
      , [ Alcotest.test_case "ordered citations" `Quick citations
        ; Alcotest.test_case "singleton with keywords" `Quick mixed
        ; Alcotest.test_case "syntax trees" `Quick syntax
        ; Alcotest.test_case "Nix document keys" `Quick keys
        ; Alcotest.test_case "BIND scopes and ownership" `Quick bind
        ; Alcotest.test_case "missing BIRD declarations" `Quick missing
        ; Alcotest.test_case "projection change" `Quick alternatives
        ; Alcotest.test_case "ordered payload paths" `Quick ordered_payload
        ; Alcotest.test_case "prefix collision" `Quick collision
        ] )
    ]
;;
