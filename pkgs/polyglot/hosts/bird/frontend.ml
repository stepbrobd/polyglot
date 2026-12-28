open Polyglot

let read ?major dir =
  Source.protect (fun () ->
    let source = Source.create dir in
    let version = Evidence.detect_version ?major source in
    let prepared = Build.read dir source in
    let manual = Manual.read ~version source in
    let evidence = Evidence.read source in
    let spell = Terminals.read source prepared evidence in
    let grammar, excluded = Language.project prepared spell in
    let grammar, program, scopes =
      Recipe.project source prepared manual evidence grammar
    in
    ( Schema.
        { language = "bird"
        ; version
        ; compiler = Version.value
        ; url = Some ("https://gitlab.nic.cz/labs/bird/-/blob/v" ^ version)
        ; files = Source.files source
        ; root = "root"
        ; identifier =
            Some
              { pattern =
                  Terminals.symbol ~quoted:evidence.text_length evidence.max_length
              ; quote = Some "'"
              }
        ; grammar = Some grammar
        ; program = Some program
        ; scopes
        ; excluded
        }
    , lazy (Discovery.alternatives ~grammar prepared scopes) ))
;;
