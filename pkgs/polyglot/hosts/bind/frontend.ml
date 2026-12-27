open Polyglot

let zone ~docs rows (kind, (header : _ Export.row)) =
  let open Schema in
  let scope = Export.Zone kind in
  let discriminator = if kind = "in-view" then "in-view" else "type" in
  let row = Export.find scope discriminator (List.map fst (rows scope)) in
  let prefix = if kind = "in-view" then "" else "type " ^ kind ^ ";\n" in
  form
    ~identity:"name"
    ~cardinality:Many
    ?docs:(docs "zone")
    ~origins:[ header.origin; row.origin ]
    ("zone-" ^ kind)
    [ "name", Word
    ; "class", Optional_arg { prefix = " "; item = Word }
    ; "body", Block (Export.id scope)
    ]
    [ Literal "zone \""
    ; Argument "name"
    ; Literal "\""
    ; Argument "class"
    ; Literal (" {\n" ^ prefix)
    ; Argument "body"
    ; Literal "\n};"
    ]
;;

let read ~descriptors root =
  Source.protect (fun () ->
    let source = Source.create root in
    let bytes = In_channel.with_open_bin descriptors In_channel.input_all in
    let configured = Yojson.Safe.from_string ~fname:descriptors bytes in
    let Discovery.{ version; scopes; rows; headers } =
      Discovery.configured source configured
    in
    Recipe.check_version version;
    let ports = Port.read source in
    let docs = Manual.find ~version (Manual.index (Source.read source Manual.path)) in
    let zones = List.map (zone ~docs rows) headers in
    let project scope =
      match scope with
      | Export.Named | View ->
        let config =
          List.filter (fun (row, _) -> row.Export.name <> "zone") (rows scope)
        in
        let s, excluded = Recipe.project ~docs ~ports scope config in
        Schema.{ s with forms = s.forms @ zones }, excluded
      | _ -> Recipe.project ~docs ~ports scope (rows scope)
    in
    let scopes, excluded = List.split (List.map project scopes) in
    let scopes = scopes @ Matches.scopes source ~docs in
    Schema.
      { language = "bind"
      ; version
      ; build =
          build
            3
            ~source_url:("https://github.com/isc-projects/bind9/blob/v" ^ version)
            ~profile:"Configured BIND maps, address match lists, views and zone kinds"
      ; files = ("descriptors.json", Source.digest bytes) :: Source.files source
      ; root = "named"
      ; program = None
      ; scopes
      ; excluded = List.concat excluded
      })
;;
