open Polyglot

let read ?major dir =
  Source.protect (fun () ->
    let source = Source.create dir in
    let version = Evidence.detect_version ?major source in
    let prepared = Build.read dir source in
    let manual = Manual.read ~version source in
    let evidence = Evidence.read source in
    let instructions = Instructions.read source in
    let spell = Terminals.read source prepared evidence instructions in
    let grammar, excluded = Language.project prepared spell in
    let grammar =
      { grammar with
        signatures = Instructions.signatures instructions prepared grammar
      ; text = evidence.lexer.text
      }
    in
    let grammar, resolve, scopes =
      Recipe.project source prepared manual evidence grammar
    in
    ( Schema.
        { language = "bird"
        ; version
        ; compiler = Version.value
        ; url = Some (Manual.source_url version)
        ; files = Source.files source
        ; root = "root"
        ; identifier =
            Some
              { pattern =
                  Terminals.symbol ~quoted:evidence.text_length evidence.max_length
              ; quote = Some "'"
              }
        ; grammar = Some grammar
        ; resolve
        ; scopes
        ; excluded
        }
    , lazy (Discovery.alternatives ~grammar prepared scopes) ))
;;
