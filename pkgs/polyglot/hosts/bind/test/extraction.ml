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
let docs reference = Manual.find ~version:"9.20.32" (Manual.index reference)
let ports = [ "port" ], [ Schema.origin "check.c" 10 ]
let descriptor ?(flags = []) codec = Discovery.{ codec; flags }

let selected = function
  | Either.Left f -> f
  | Right e -> failf "unexpected exclusion %s" e.Schema.reason
;;

let project ?(reference = manual) source =
  let rows = Export.parse Options ("options {\n" ^ source ^ "};") in
  let row = Export.find Options "check-names" rows in
  Recipe.select
    ~docs:(docs reference)
    ~ports
    Options
    (row, descriptor ~flags:[ "multi" ] (Other "checknames"))
  |> selected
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
    [ manual ^ manual; ".. namedconf:statement:: check-names\n\n   :short: Elsewhere." ]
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
  let descriptors =
    [ descriptor (Enum [ "primary"; "secondary" ])
    ; descriptor (Enum [ "fail"; "ignore" ])
    ; descriptor ~flags:[ "obsolete" ] (Other "string")
    ]
  in
  let scope, excluded =
    Recipe.project ~docs:(docs manual) ~ports Primary_zone (List.combine rows descriptors)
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

let scalars () =
  let select ?(reference = "") source desc =
    let rows = Export.parse Options ("options {\n" ^ source ^ "\n};") in
    Recipe.select ~docs:(docs reference) ~ports Options (List.hd rows, desc)
  in
  let reference = "   .. namedconf:statement:: future\n      :short: New option.\n" in
  let form =
    select ~reference "future <integer>; // not configured" (descriptor Uint32)
    |> selected
  in
  check string "nested statement" "New option." (Option.get form.docs).text;
  check bool "uint32" true (form.args = [ "value", Integer [ 0L, 4294967295L ] ]);
  let repeated =
    select
      "future <boolean>; // may occur multiple times"
      (descriptor ~flags:[ "multi" ] Boolean)
    |> selected
  in
  check bool "absent documentation" true (Option.is_none repeated.docs);
  check
    bool
    "Boolean list"
    true
    (repeated.cardinality = Many
     && repeated.args = [ "value", Boolean { yes = "yes"; no = "no" } ]);
  let enum = select "future ( a | b );" (descriptor (Enum [ "b"; "a" ])) |> selected in
  check bool "configured order" true (enum.args = [ "value", Enum [ "b"; "a" ] ]);
  let port = select "port <integer>;" (descriptor Uint32) |> selected in
  check bool "port refinement" true (port.args = [ "value", Integer [ 0L, 65534L ] ]);
  check int "port origins" 2 (List.length port.origins);
  let excluded desc =
    match select "future <boolean>;" desc with
    | Left _ -> fail "expected an exclusion"
    | Right e -> e.reason
  in
  check
    string
    "disabled"
    "not configured"
    (excluded (descriptor ~flags:[ "notconfigured" ] Boolean));
  check string "callback" "callback" (excluded (descriptor ~flags:[ "callback" ] Boolean));
  check string "opaque" "unsupported descriptor" (excluded (descriptor (Other "boolean")));
  List.iter
    (fun (syntax, d) ->
       reject "doc/misc/options:2: expected options." (fun () -> select syntax d))
    [ "future ( a | c );", descriptor (Enum [ "a"; "b" ])
    ; "future <integer>;", descriptor Boolean
    ; "future <boolean>; // obsolete", descriptor Boolean
    ; "port <boolean>;", descriptor Boolean
    ; "port <integer>; // may occur multiple times", descriptor ~flags:[ "multi" ] Uint32
    ]
;;

let evidence () =
  List.iter Recipe.check_version [ "9.20.31"; "9.20.32" ];
  reject "configure.ac:" (fun () -> Recipe.check_version "9.21.1");
  let body = "static int\ncheck(int level) {\n  return level == 0;\n}" in
  let read source =
    Port.sections
      "check.c"
      source
      (Source.digest "")
      "check"
      (Source.digest "static int\ncheck(int level) {\nreturn level == 0;\n}")
    |> fst
  in
  let moved = read ("/* unrelated */\n\n" ^ body) in
  check (pair int int) "moved lines" (3, 6) (moved.line, moved.last);
  List.iter
    (fun source -> reject "check.c: stale options.port" (fun () -> read source))
    [ body ^ "\n" ^ body
    ; "#define UINT16_MAX 3\n" ^ body
    ; "static int\ncheck(int level) {\n  return level != 0;\n}"
    ]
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
        ; test_case "configured scalars" `Quick scalars
        ; test_case "port evidence" `Quick evidence
        ] )
    ]
;;
