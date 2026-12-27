open Polyglot

let read ?major dir =
  Source.protect (fun () ->
    let source = Source.create dir in
    let version = Evidence.version ?major source in
    let prepared = Build.read dir source in
    let manual = Manual.lookup ~version (Manual.read source) in
    let scopes = Recipe.project prepared manual (Evidence.read source) in
    Schema.
      { language = "bird"
      ; version
      ; build =
          build
            1
            ~source_url:("https://gitlab.nic.cz/labs/bird/-/blob/v" ^ version)
            ~profile:"Configured grammar with Device, BGP and IPv4"
      ; files = Source.files source
      ; root = "root"
      ; program = None
      ; scopes
      ; excluded = Recipe.exclusions prepared scopes
      })
;;
