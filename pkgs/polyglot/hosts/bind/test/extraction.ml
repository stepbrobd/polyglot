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
    Export.parse (Zone "primary") "zone <string> [ <class> ] { type secondary; };");
  List.iter
    (fun body ->
       reject "doc/misc/in-view.zoneopt:" (fun () ->
         Export.parse (Zone "in-view") ("zone <string> [ <class> ] { " ^ body ^ " };")))
    [ "type in-view;"; "in-view <integer>;"; "in-view <string>; type primary;" ];
  reject "doc/misc/options:1: invalid view" (fun () ->
    Export.parse View "view <string> { }; // may occur multiple times")
;;

let fixture f =
  let files =
    [ ( "configure.ac"
      , {|m4_define([bind_VERSION_MAJOR], 9)dnl
m4_define([bind_VERSION_MINOR], 20)dnl
m4_define([bind_VERSION_PATCH], 32)dnl
m4_define([bind_VERSION_EXTRA], )dnl|}
      )
    ; "doc/misc/Makefile.am", "OPTIONS_FILES = primary.zoneopt in-view.zoneopt"
    ; ( "doc/misc/options"
      , {|acl <string> { <address_match_element>; ... }; // may occur multiple times
options {
  rate-limit {
    future <integer>;
  };
};
view <string> [ <class> ] {
  match-clients { <address_match_element>; ... };
}; // may occur multiple times
routes { zone <string> [ size <integer> ] [ data { <unspecified-text> } ] [ kind <string> ]; ... };
extra [ tag <integer> ] [ { <unspecified-text> } ];|}
      )
    ; ( "doc/misc/primary.zoneopt"
      , {|zone <string> [ <class> ] {
  type primary;
  file <quoted_string>;
};|}
      )
    ; "doc/misc/in-view.zoneopt", "\n\nzone <string> [ <class> ] { in-view <string>; };"
    ]
  in
  let dir = Filename.temp_dir "bind" "" in
  let path = Filename.concat dir in
  let dirs = [ path "doc"; path "doc/misc" ] in
  List.iter (fun d -> Sys.mkdir d 0o700) dirs;
  let write (file, text) =
    Out_channel.with_open_bin (path file) (fun ch -> output_string ch text)
  in
  List.iter write files;
  Fun.protect
    ~finally:(fun () ->
      List.iter (fun (file, _) -> Sys.remove (path file)) files;
      List.iter Sys.rmdir (List.rev dirs);
      Sys.rmdir dir)
    (fun () -> f (Source.create dir))
;;

let discovery source =
  let strings xs = `List (List.map (fun x -> `String x) xs) in
  let node
        ?(fields = [])
        ?(choices = [])
        ?(ty = "t")
        ?(syntax = "")
        ?(flags = [])
        name
        codec
    =
    [ "name", `String name
    ; "flags", strings flags
    ; "type", `String ty
    ; "codec", `String codec
    ; "fields", `List (List.map (fun x -> `Assoc x) fields)
    ; "choices", strings choices
    ; "syntax", `String syntax
    ]
  in
  let clause ?(flags = []) scope fields =
    `Assoc
      (("scope", `String scope)
       :: ("flags", strings flags)
       :: List.remove_assoc "flags" fields)
  in
  let multi = clause ~flags:[ "multi" ] "named" in
  let name = node "name" "string" in
  let cls = node ~ty:"optional_class" ~syntax:"[ <class> ]" "class" "other" in
  let map = node "options" "map" in
  let zone = node "options" "zone-map" in
  let item =
    node ~ty:"address_match_element" ~syntax:"<address_match_element>" "item" "other"
  in
  let aml name = node ~fields:[ item ] name "aml" in
  let future = clause "options.rate-limit" (node "future" "uint32") in
  let start = node ~fields:[ node "zone" "string" ] "zone name" "keyword" in
  let alias = node ~flags:[ "nodoc" ] "old-size" "uint32" in
  let limit_field = node ~flags:[ "experimental" ] "size" "uint32" in
  let data = node ~flags:[ "notconfigured" ] "data" "bracketed" in
  let kind = node "kind" "unquoted" in
  let tag = node ~fields:[ node "tag" "uint32" ] "id" "optional-keyword" in
  let extra = [ tag; node "parameters" "optional-bracketed" ] in
  let read
        ?(acl = [ name; aml "value" ])
        ?(view = [ name; cls; map ])
        ?(inner = [ name; cls; zone ])
        ?(clients = aml "match-clients")
        ?(limit = [ future ])
        ?(routes = [ start; alias; limit_field; data; kind ])
        ?(extra = extra)
        ?(private_ = node "private" "sensitive")
        ?(file = node "file" "quoted")
        ?(kinds = [ "primary"; "master" ])
        ?(registration = true)
        ()
    =
    let register scope fields =
      clause ~flags:[ "multi"; "nodoc" ] scope (node ~fields "zone" "tuple")
    in
    let clauses =
      [ multi (node ~fields:acl "acl" "tuple")
      ; clause "named" map
      ; multi (node ~fields:view "view" "tuple")
      ; register "named" [ name; cls; zone ]
      ; clause "options" (node "rate-limit" "map")
      ; clause "view" clients
      ; clause "zone.primary" (node ~choices:kinds "type" "enum")
      ; clause "zone.primary" file
      ; clause "zone.in-view" (node "in-view" "string")
      ; clause
          "named"
          (node ~fields:[ node ~fields:routes "item" "options-tuple" ] "routes" "list")
      ; clause "named" (node ~fields:extra "extra" "tuple")
      ; clause ~flags:[ "nodoc" ] "named" private_
      ]
      @ limit
      @ if registration then [ register "view" inner ] else []
    in
    Discovery.configured
      ~origin:(Schema.origin "descriptors.json" 1)
      source
      (`Assoc [ "version", `String "9.20.32"; "clauses", `List clauses ])
  in
  let { Discovery.rows; headers; registrations; _ } = read () in
  let inherited = List.assoc "in-view" headers in
  check int "shifted zone header" 3 inherited.origin.line;
  let get scope name = List.find (fun (row, _) -> row.Export.name = name) (rows scope) in
  let header, zone_desc = get View "zone" in
  check (list string) "hidden registration" [ "multi"; "nodoc" ] zone_desc.flags;
  check string "zone header" "doc/misc/primary.zoneopt" header.origin.path;
  check (pair int int) "header span" (1, 1) (header.origin.line, header.origin.last);
  let _, file = get (Zone "primary") "file" in
  check bool "quoted file" true (file.codec = Quoted);
  let _, clients = get View "match-clients" in
  check bool "address match list" true (clients.codec = Aml);
  let hidden, private_ = get Named "private" in
  check string "hidden evidence" "descriptors.json" hidden.origin.path;
  check
    bool
    "hidden descriptor"
    true
    (private_ = Discovery.{ flags = [ "nodoc" ]; codec = Sensitive });
  let _, routes = get Named "routes" in
  check
    bool
    "positional header and keyed options"
    true
    (routes.codec
     = List
         ( "t"
         , Keyed
             [ "zone name", Keyword { optional = false; name = "zone"; item = String }
             ; "old-size", Uint32
             ; "size", Uint32
             ; "data", Bracketed
             ; "kind", Unquoted
             ] ));
  let items = Fields.products (rows Named) in
  (match items with
   | [ { id = "items.t"; forms = [ { name = "zone"; args; _ } ] } ] ->
     check
       (list string)
       "new list arguments"
       [ "name"; "old-size"; "size"; "data"; "kind" ]
       (List.map fst args);
     check
       bool
       "keyed integer"
       true
       (List.assoc "size" args = Schema.optional ~prefix:" size " Fields.uint32)
   | _ -> fail "missing list element");
  let _, more = get Named "extra" in
  check
    bool
    "optional keyword and text"
    true
    (more.codec
     = Tuple
         [ "id", Keyword { optional = true; name = "tag"; item = Uint32 }
         ; "parameters", Optional_bracketed
         ]);
  let _, _, registration =
    List.find (fun (key, _, _) -> key = ("named", "routes")) (Lazy.force registrations)
  in
  let get key json = Json.get key (Json.fields key json) key in
  let fields = get "fields" in
  let routes = Inventory.encode_entry registration |> get "facts" |> get "descriptor" in
  let route = fields routes |> Json.list "routes" |> List.hd in
  let flags = fields route |> Json.list "item" |> List.map (get "flags") in
  check
    bool
    "retained nested flags"
    true
    (flags
     = List.map strings [ []; [ "nodoc" ]; [ "experimental" ]; [ "notconfigured" ]; [] ]);
  let reject prefix f = reject prefix (fun () -> ignore (f ())) in
  reject "named.routes.item:" (read ~routes:[]);
  reject "named.routes.item:" (read ~routes:[ start; node "bad key" "boolean" ]);
  reject
    "named.routes.item: duplicate"
    (read ~routes:[ start; limit_field; node "SIZE" "uint32" ]);
  reject "named.routes.item.old-size: unexpected" (read ~routes:[ alias ]);
  reject
    "named.routes.item.size: unexpected"
    (read ~routes:[ start; node ~flags:[ "multi" ] "size" "uint32" ]);
  reject "named.extra.old-size: unexpected" (read ~extra:[ alias ]);
  reject "named.extra.id:" (read ~extra:[ node "id" "optional-keyword" ]);
  reject "named.extra.id:" (read ~extra:[ node ~fields:[ name; item ] "id" "keyword" ]);
  reject
    "named.private.options:"
    (read ~private_:(node ~fields:[ map; name ] "private" "tuple"));
  reject
    "named.private.options:"
    (read ~private_:(node ~fields:[ map ] "private" "keyword"));
  reject "doc/misc/options:10: named.routes" (read ~routes:[ start; limit_field; kind ]);
  reject
    "doc/misc/options:10: named.routes"
    (read ~routes:[ start; node "old-size" "uint32"; limit_field; data; kind ]);
  reject
    "doc/misc/options:11: named.extra"
    (read ~extra:[ tag; node "parameters" "bracketed" ]);
  reject "doc/misc/options:1: named.acl" (read ~acl:[ aml "value"; name ]);
  reject "doc/misc/options:7: named.view" (read ~view:[ name; map ]);
  reject "named.view.options:" (read ~view:[ name; cls; zone ]);
  reject "view.zone.options:" (read ~inner:[ name; cls; map ]);
  reject "zone.primary.type: zone choices" (read ~kinds:[ "primary"; "future" ]);
  reject
    "view.match-clients:"
    (read ~clients:(node ~fields:[ name ] "match-clients" "aml"));
  reject
    "doc/misc/options:8: view.match-clients"
    (read ~clients:(node ~fields:[ item ] "match-clients" "list"));
  reject
    "doc/misc/primary.zoneopt:3: zone.primary.file"
    (read ~file:(node "file" "string"));
  reject "missing BIND descriptor for view.zone" (read ~registration:false);
  reject "missing BIND descriptor for options.rate-limit.future" (read ~limit:[]);
  reject
    "options.rate-limit.future: unknown BIND clause flag"
    (read
       ~limit:[ clause ~flags:[ "new" ] "options.rate-limit" (node "future" "uint32") ]);
  reject
    "doc/misc/options:4: options.rate-limit.future"
    (read ~limit:[ clause "options.rate-limit" (node "future" "boolean") ]);
  reject "duplicate BIND descriptor" (read ~limit:[ future; future ])
;;

let manual =
  ".. namedconf:statement:: check-names\n   :tags: query\n   :short: Check names.\n"
;;

let choices = "check-names ( response | primary ) ( ignore | warn );"
let repeated = choices ^ " // may occur multiple times\n"
let docs reference = Manual.find ~version:"9.20.32" (Manual.index reference)
let network _ = fail "unexpected network operand"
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
    ~network
    Options
    ( row
    , descriptor
        ~flags:[ "multi" ]
        (Tuple
           [ "type", Enum [ "response"; "primary" ]; "mode", Enum [ "ignore"; "warn" ] ])
    )
  |> selected
;;

let projection () =
  let wrapped =
    project
      ~reference:
        (manual |> String.trim |> fun s -> s ^ "\n       Across lines.\n   :tags: more\n")
      repeated
  in
  let summary = Option.get wrapped.docs in
  check string "continued description" "Check names. Across lines." summary.text;
  check int "complete span" 4 summary.origin.last;
  let form = project repeated in
  check bool "repetition" true (form.cardinality = Many);
  let doc = Option.get form.docs in
  check
    string
    "manual roles"
    "RFC 2671 and `named`"
    (Manual.summary ":rfc:`2671` and :iscman:`named`");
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
    [ manual ^ manual; manual ^ "   :short: Duplicate.\n" ];
  let reference = ".. namedconf:statement:: check-names\n\n   :short: Elsewhere." in
  check bool "ignore unrelated text" true ((project ~reference repeated).docs = None)
;;

let zone () =
  let rows =
    Export.parse
      (Zone "primary")
      {|zone <string> [ <class> ] {
  type primary;
  check-names ( fail | ignore );
  legacy <string>; // obsolete
};|}
  in
  let descriptors =
    [ descriptor (Enum [ "primary"; "secondary" ])
    ; descriptor (Enum [ "fail"; "ignore" ])
    ; descriptor ~flags:[ "obsolete" ] String
    ]
  in
  let scope, excluded =
    Recipe.project
      ~docs:(docs manual)
      ~ports
      ~network
      (Zone "primary")
      (List.combine rows descriptors)
  in
  check string "zone scope" "zone.primary" scope.id;
  check
    (list string)
    "exclusions"
    [ "scope discriminator" ]
    (List.map (fun entry -> entry.Schema.reason) excluded);
  match scope.forms with
  | [ { name = "check-names"
      ; cardinality = Optional
      ; args = [ ("value", Enum choices) ]
      ; docs
      ; _
      }
    ; { name = "legacy"; args = [ ("value", Escaped (Some _)) ]; review = Some _; _ }
    ] ->
    check (list string) "scalar policy" [ "fail"; "ignore" ] choices;
    check bool "shared manual entry" true (docs = (project repeated).docs)
  | _ -> fail "expected one optional zone policy"
;;

let scalars () =
  let select ?(reference = "") source desc =
    let rows = Export.parse Options ("options {\n" ^ source ^ "\n};") in
    Recipe.select ~docs:(docs reference) ~ports ~network Options (List.hd rows, desc)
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
  let query group =
    let syntax = group ^ " ( <ipv4_address> | * | none )" in
    select ("query-source " ^ syntax ^ ";") (descriptor (Other ("querysource4", syntax)))
  in
  let source = selected (query "[ address ]") in
  check bool "optional keyword" true (source.args = [ "value", Variant "querysource4" ]);
  check
    bool
    "mandatory prefix"
    true
    (Either.is_right (query "( automatic <integer> | explicit <integer> )"));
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
  check
    bool
    "callback"
    true
    (Either.is_left
       (select "future <boolean>;" (descriptor ~flags:[ "callback" ] Boolean)));
  check
    string
    "opaque"
    "unsupported descriptor"
    (excluded (descriptor (Other ("boolean", "<boolean>"))));
  List.iter
    (fun (syntax, d) ->
       reject "doc/misc/options:2: expected options." (fun () -> select syntax d))
    [ "future ( a | c );", descriptor (Enum [ "a"; "b" ])
    ; "future <integer>;", descriptor Boolean
    ; "future <boolean>; // obsolete", descriptor Boolean
    ; "port <boolean>;", descriptor Boolean
    ; "port <quoted_string>;", descriptor Quoted
    ; "port <string>;", descriptor String
    ; "port <integer>; // obsolete", descriptor ~flags:[ "obsolete" ] Uint32
    ; "port <integer>; // may occur multiple times", descriptor ~flags:[ "multi" ] Uint32
    ]
;;

let tuples () =
  let derive fields =
    let row =
      Export.parse Options "options { future <integer> [ attempts <integer> ]; };"
      |> List.hd
    in
    Recipe.select ~docs:(docs "") ~ports ~network Options (row, descriptor (Tuple fields))
  in
  let fields name =
    [ "limit", Discovery.Uint32
    ; "attempts", Keyword { name; optional = true; item = Uint32 }
    ]
  in
  let form = selected (derive (fields "attempts")) in
  check
    bool
    "new tuple"
    true
    (form.args
     = [ "limit", Fields.uint32
       ; "attempts", Schema.optional ~prefix:" attempts " Fields.uint32
       ]);
  check
    bool
    "keyword spelling is independent of the slot label"
    true
    (List.assoc "attempts" (selected (derive (fields "count"))).args
     = Schema.optional ~prefix:" count " Fields.uint32);
  check
    bool
    "unrecognized placeholder"
    true
    (Option.is_none (Fields.alternatives [ "none"; "<future>" ]));
  check
    bool
    "Boolean extended by keywords"
    true
    (Fields.alternatives [ "explicit"; "<boolean>" ]
     = Some (Or_token { item = Fields.boolean; tokens = [ "explicit" ] }));
  let endpoint ty =
    Fields.list_item
      ~label:"entry"
      (Other
         ( "sockaddrtls"
         , "( <ipv4_address> | <ipv6_address> ) [ port <integer> ] [ tls " ^ ty ^ " ]" ))
  in
  check (option string) "forwarder" (Some "forwarder") (endpoint "<string>");
  check (option string) "unrecognized forwarder" None (endpoint "<new>")
;;

let evidence () =
  List.iter Recipe.check_version [ "9.20.31"; "9.20.32" ];
  reject "configure.ac:" (fun () -> Recipe.check_version "9.21.1");
  let body = "static int\ncheck(int level) {\n  return level == 0;\n}" in
  let read source =
    Port.sections
      "check.c"
      (String.split_on_char '\n' source |> Array.of_list)
      (Source.digest "")
      "check"
      (Source.digest "static int\ncheck(int level) {\nreturn level == 0;\n}")
    |> fst
  in
  check int "skip a prototype" 3 (read ("static int\ncheck(int level);\n" ^ body)).line;
  let next = "\nstatic int\nnext(void) {\n  return 0;\n}" in
  List.iter
    (fun text ->
       reject "check.c: expected one complete definition of check" (fun () ->
         read (text ^ next)))
    [ "static int\ncheck(int level);"; "static int\ncheck(int level) {\n  return 0;" ];
  let moved = read ("/* unrelated */\n\n" ^ body) in
  check (pair int int) "moved lines" (3, 6) (moved.line, moved.last);
  reject "check.c: expected one complete definition of check" (fun () ->
    read (body ^ "\n" ^ body));
  List.iter
    (fun source -> reject "check.c: stale options.port" (fun () -> read source))
    [ "#define UINT16_MAX 3\n" ^ body
    ; "static int\ncheck(int level) {\n  return level != 0;\n}"
    ]
;;

let sections () =
  let read source =
    C_source.section "test.c" (Array.of_list (String.split_on_char '\n' source)) "parse"
    |> fst
  in
  let prototype = "void\nparse(int a,\n      int b);\n" in
  let body = "void\nparse(int a, int b) {\n  use(a, b);\n}" in
  let origin = read (prototype ^ body) in
  check (pair int int) "definition" (4, 7) (origin.line, origin.last);
  List.iter
    (fun s -> reject "test.c: expected one complete definition" (fun () -> read s))
    [ prototype; prototype ^ "void\nparse(int a) {\n"; body ^ "\n" ^ body ]
;;

let () =
  run
    "BIND"
    [ ( "export"
      , [ test_case "scope and flags" `Quick boundaries
        ; test_case "malformed export" `Quick malformed
        ; test_case "configured maps and tuples" `Quick (fun () -> fixture discovery)
        ] )
    ; ( "recipe"
      , [ test_case "selectors and manual" `Quick projection
        ; test_case "primary zone" `Quick zone
        ; test_case "configured scalars" `Quick scalars
        ; test_case "tuple fields and alternatives" `Quick tuples
        ; test_case "source definitions" `Quick sections
        ; test_case "port evidence" `Quick evidence
        ] )
    ]
;;
