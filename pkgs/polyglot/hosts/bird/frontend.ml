open Polyglot

let read ?major dir =
  Source.protect (fun () ->
    let source = Source.create dir in
    let version = Evidence.detect_version ?major source in
    let prepared = Build.read dir source in
    let manual = Manual.read ~version source in
    let program, scopes = Recipe.project source prepared manual (Evidence.read source) in
    Schema.
      { language = "bird"
      ; version
      ; build =
          build
            6
            ~source_url:("https://gitlab.nic.cz/labs/bird/-/blob/v" ^ version)
            ~profile:
              "Tables, devices, BGP templates, peers, channels and straight-line integer \
               functions and filters"
      ; files = Source.files source
      ; root = "root"
      ; program = Some program
      ; scopes
      ; excluded = Recipe.exclusions prepared scopes
      })
;;
