open Polyglot

let read ?major dir =
  Source.protect (fun () ->
    let source = Source.create dir in
    let version = Evidence.version ?major source in
    let prepared = Build.read dir source in
    let manual = Manual.lookup ~version (Manual.read source) in
    let program, scopes =
      Recipe.project source prepared ~version manual (Evidence.read source)
    in
    Schema.
      { language = "bird"
      ; version
      ; build =
          build
            2
            ~source_url:("https://gitlab.nic.cz/labs/bird/-/blob/v" ^ version)
            ~profile:"Device, BGP, IPv4 and straight-line integer functions and filters"
      ; files = Source.files source
      ; root = "root"
      ; program = Some program
      ; scopes
      ; excluded = Recipe.exclusions prepared scopes
      })
;;
