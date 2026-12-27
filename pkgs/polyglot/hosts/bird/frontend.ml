open Polyglot

let read dir =
  Source.protect (fun () ->
    let source = Source.create dir in
    let prepared = Build.read dir source in
    Recipe.check_source source;
    let scopes =
      Recipe.project prepared (Manual.read source) (Recipe.identifier source)
    in
    Schema.
      { language = "bird"
      ; version = Recipe.version
      ; build =
          build
            1
            ~source_url:("https://gitlab.nic.cz/labs/bird/-/blob/v" ^ Recipe.version)
            ~profile:"Configured grammar with Device, BGP and IPv4"
      ; files = Source.files source
      ; root = "root"
      ; scopes
      ; excluded = Recipe.exclusions prepared scopes
      })
;;
