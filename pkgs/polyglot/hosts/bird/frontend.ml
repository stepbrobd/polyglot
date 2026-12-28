open Polyglot

let read ?major dir =
  Source.protect (fun () ->
    let source = Source.create dir in
    let version = Evidence.detect_version ?major source in
    let prepared = Build.read dir source in
    if not (Build.has_bgp prepared.rules)
    then Source.fail "BGP is unavailable in this BIRD build";
    let manual = Manual.read ~version source in
    let evidence = Evidence.read source in
    let spell = Terminals.read source prepared ~max_length:evidence.max_length in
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
        ; grammar = Some grammar
        ; program = Some program
        ; scopes
        ; excluded
        }
    , lazy (Discovery.alternatives ~grammar prepared scopes) ))
;;
