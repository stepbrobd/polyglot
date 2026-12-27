open Polyglot

let read ~descriptors root =
  Source.protect (fun () ->
    let source = Source.create root in
    let bytes = In_channel.with_open_bin descriptors In_channel.input_all in
    let configured = Yojson.Safe.from_string ~fname:descriptors bytes in
    let version, rows = Discovery.configured source configured in
    Recipe.check_version version;
    let ports = Port.read source in
    let docs = Manual.find ~version (Manual.index (Source.read source Manual.path)) in
    let project scope = Recipe.project ~docs ~ports scope (rows scope) in
    let options, global = project Export.Options in
    let primary, zone = project (Export.Zone "primary") in
    Schema.
      { language = "bind"
      ; version
      ; build =
          build
            2
            ~source_url:("https://github.com/isc-projects/bind9/blob/v" ^ version)
            ~profile:"Configured BIND descriptors for options and primary zones"
      ; files = ("descriptors.json", Source.digest bytes) :: Source.files source
      ; root = options.id
      ; program = None
      ; scopes = [ options; primary ]
      ; excluded = global @ zone
      })
;;
