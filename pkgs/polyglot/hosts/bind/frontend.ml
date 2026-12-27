open Polyglot

let read root =
  Source.protect (fun () ->
    let source = Source.create root in
    Recipe.check_version source;
    let port = Recipe.check_port source in
    let docs = Manual.index (Source.read source Manual.path) in
    let project scope =
      Source.read source (Export.path scope)
      |> Export.parse scope
      |> Recipe.project ~docs ~port scope
    in
    let options, global = project Export.Options in
    let primary, zone = project Export.Primary_zone in
    Schema.
      { language = "bind"
      ; version = Recipe.version
      ; build =
          build
            1
            ~source_url:("https://github.com/isc-projects/bind9/blob/v" ^ Recipe.version)
            ~profile:"Release grammar exports for options and primary zones"
      ; files = Source.files source
      ; root = options.id
      ; program = None
      ; scopes = [ options; primary ]
      ; excluded = global @ zone
      })
;;
