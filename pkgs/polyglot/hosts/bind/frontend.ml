open Polyglot

let zone ~docs rows (kind, (header : _ Export.row)) =
  let open Schema in
  let scope = Export.Zone kind in
  let discriminator = if kind = "in-view" then "in-view" else "type" in
  let entries = rows scope in
  let row = Export.find scope discriminator (List.map fst entries) in
  let descriptor : Discovery.descriptor = List.assoc row entries in
  if descriptor.flags <> [] then Source.fail "disabled zone discriminator for %s" kind;
  let argument, body =
    if kind = "in-view"
    then (
      if List.length entries <> 1 then Source.fail "unexpected clauses in in-view zone";
      ("view", Matches.quoted), [ Literal "in-view "; Argument "view"; Literal ";" ])
    else
      ( ("body", Block (Export.id scope))
      , [ Literal ("type " ^ kind ^ ";\n"); Argument "body" ] )
  in
  form
    ~identity:"name"
    ~cardinality:Many
    ?docs:(docs "zone")
    ~origins:[ header.origin; row.origin ]
    ("zone-" ^ kind)
    [ "name", Word; "class", Optional_arg { prefix = " "; item = Word }; argument ]
    ([ Literal "zone \""
     ; Argument "name"
     ; Literal "\""
     ; Argument "class"
     ; Literal " {\n"
     ]
     @ body
     @ [ Literal "\n};" ])
;;

let read ~descriptors root =
  Source.protect (fun () ->
    let source = Source.create root in
    let bytes = In_channel.with_open_bin descriptors In_channel.input_all in
    let configured = Yojson.Safe.from_string ~fname:descriptors bytes in
    let Discovery.{ version; scopes; rows; headers; unexported } =
      Discovery.configured source configured
    in
    Recipe.check_version version;
    let parser = C_source.read source "lib/isccfg/parser.c" in
    let named = C_source.read source "lib/isccfg/namedconf.c" in
    let ports = Port.read source ~parser in
    let docs = Manual.read ~version source in
    let descriptor_origin =
      let last =
        String.fold_left
          (fun n c -> if c = '\n' then n + 1 else n)
          (if String.ends_with ~suffix:"\n" bytes then 0 else 1)
          bytes
      in
      Schema.origin "descriptors.json" ~last 1
    in
    let hidden =
      List.map
        (fun (id, name, reason) ->
           Schema.{ scope = id; name; reason; count = 1; origin = descriptor_origin })
        unexported
    in
    let zones = List.map (zone ~docs rows) headers in
    let project scope =
      match scope with
      | Export.Named | View ->
        let config =
          List.filter (fun (row, _) -> row.Export.name <> "zone") (rows scope)
        in
        let s, excluded = Recipe.project ~docs ~ports scope config in
        let available, blocked =
          List.partition
            (fun (f : Schema.form) -> scope = View || f.name <> "zone-in-view")
            zones
        in
        let omit (f : Schema.form) =
          Schema.
            { scope = s.id
            ; name = f.name
            ; reason = "in-view requires an earlier view"
            ; count = 1
            ; origin = List.hd f.origins
            }
        in
        Schema.{ s with forms = s.forms @ available }, List.map omit blocked @ excluded
      | _ -> Recipe.project ~docs ~ports scope (rows scope)
    in
    let scopes, excluded = List.split (List.map project scopes) in
    let scopes = List.map (Port.header_limits source) scopes in
    let scopes =
      scopes @ Matches.scopes ~docs ~parser @ Fields.scopes ~docs ~parser ~named
    in
    Schema.
      { language = "bind"
      ; version
      ; build =
          build
            4
            ~source_url:("https://github.com/isc-projects/bind9/blob/v" ^ version)
            ~profile:"Configured BIND maps, address match lists, views and zone kinds"
      ; files = ("descriptors.json", Source.digest bytes) :: Source.files source
      ; root = "named"
      ; program = None
      ; scopes
      ; excluded = hidden @ List.concat excluded
      })
;;
