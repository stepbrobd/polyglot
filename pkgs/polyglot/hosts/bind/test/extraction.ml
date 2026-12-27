open Polyglot
open Polyglot_bind
open Alcotest

let reject prefix f =
  match Source.protect f with
  | Error message when String.starts_with ~prefix message -> ()
  | Error message -> failf "expected %S, got %S" prefix message
  | Ok _ -> failf "expected %S" prefix
;;

let boundaries () =
  let rows =
    Export.parse
      Options
      {|view <string> { options { recursion <integer>; }; };
options {
  nested {
    recursion <integer>;
    token "quoted \" };//";
  }; // experimental
  recursion <boolean>;
  dnsrps-enable <boolean>; // not configured
};|}
  in
  check
    (list string)
    "direct children"
    [ "nested"; "recursion"; "dnsrps-enable" ]
    (List.map (fun row -> row.Export.name) rows);
  let nested = Export.find Options "nested" rows in
  check (pair int int) "span" (3, 6) (nested.origin.line, nested.origin.last);
  check (list string) "block flag" [ "experimental" ] nested.flags;
  let unavailable = Export.find Options "dnsrps-enable" rows in
  check (list string) "feature flag" [ "not configured" ] unavailable.flags;
  check
    string
    "declaration text"
    "dnsrps-enable <boolean>; // not configured"
    unavailable.text
;;

let malformed () =
  List.iter
    (fun s -> reject "doc/misc/options:" (fun () -> Export.parse Options s))
    [ "options { port ([)]; };"
    ; "options { port <integer>\nrecursion <boolean>; };"
    ; "options { port <integer>; }"
    ; "options { directory \"unfinished; };"
    ; "options { directory <string>;"
    ; "options { port; }; options { recursion; };"
    ; "options { port; }; // not configured"
    ];
  reject "doc/misc/primary.zoneopt:" (fun () ->
    Export.parse Primary_zone "zone <string> [ <class> ] { type secondary; };")
;;

let manual =
  ".. namedconf:statement:: check-names\n   :tags: query\n   :short: Check names.\n"
;;

let choices = "check-names ( response | primary ) ( ignore | warn );"
let repeated = choices ^ " // may occur multiple times\n"

let project ?(reference = manual) source =
  let rows = Export.parse Options ("options {\n" ^ source ^ "};") in
  Recipe.select
    ~docs:(Manual.index reference)
    ~port:[]
    Options
    rows
    ("check-names", Class_policy)
;;

let projection () =
  let form = project repeated in
  check bool "repetition" true (form.cardinality = Many);
  let doc = Option.get form.docs in
  check string "summary" "Check names." doc.text;
  check (pair int int) "manual span" (1, 3) (doc.origin.line, doc.origin.last);
  check
    string
    "manual link"
    "https://bind9.readthedocs.io/en/v9.20.32/reference.html#namedconf-statement-check-names"
    doc.anchor;
  check
    bool
    "choice order"
    true
    (form.args
     = [ "class", Enum [ "response"; "primary" ]; "policy", Enum [ "ignore"; "warn" ] ]);
  reject "doc/misc/options:2: ambiguous options.check-names" (fun () ->
    project (repeated ^ repeated));
  List.iter
    (fun s ->
       reject "doc/misc/options:2: expected options.check-names" (fun () -> project s))
    [ choices
    ; "check-names <string>; // may occur multiple times\n"
    ; "check-names ( warn | fail ) ( response | primary ); // may occur multiple times\n"
    ];
  List.iter
    (fun reference ->
       reject "doc/arm/reference.rst:" (fun () -> project ~reference repeated))
    [ ""
    ; manual ^ manual
    ; ".. namedconf:statement:: check-names\n\n   :short: Elsewhere."
    ]
;;

let zone () =
  let rows =
    Export.parse
      Primary_zone
      {|zone <string> [ <class> ] {
  type primary;
  check-names ( fail | ignore );
  legacy <string>; // obsolete
};|}
  in
  let scope, excluded =
    Recipe.project ~docs:(Manual.index manual) ~port:[] Primary_zone rows
  in
  check string "zone scope" "zone.primary" scope.id;
  check
    (list string)
    "exclusions"
    [ "scope discriminator"; "obsolete" ]
    (List.map (fun entry -> entry.Schema.reason) excluded);
  match scope.forms with
  | [ { name = "check-names"
      ; cardinality = Optional
      ; args = [ ("value", Enum choices) ]
      ; docs
      ; _
      }
    ] ->
    check (list string) "scalar policy" [ "fail"; "ignore" ] choices;
    check bool "shared manual entry" true (docs = (project repeated).docs)
  | _ -> fail "expected one optional zone policy"
;;

let () =
  run
    "BIND"
    [ ( "export"
      , [ test_case "scope and flags" `Quick boundaries
        ; test_case "malformed export" `Quick malformed
        ] )
    ; ( "recipe"
      , [ test_case "selectors and manual" `Quick projection
        ; test_case "primary zone" `Quick zone
        ] )
    ]
;;
