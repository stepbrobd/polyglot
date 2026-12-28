open Polyglot
open Polyglot_bison

let read dir =
  Source.protect (fun () ->
    let build = Build.read dir in
    let lexer = Lexer.read build in
    Lexer.check build lexer;
    let grammar, excluded =
      Projection.make
        ~scope:"root"
        ~origin:(fun r -> r.physical)
        ~outside:Build.outside
        build.rules
        (Lexer.spell lexer)
    in
    let scopes = Recipe.project build lexer in
    ( Schema.
        { language = "openntpd"
        ; version = build.version
        ; compiler = Version.value
        ; url = None
        ; files = Source.files build.source
        ; root = "root"
        ; identifier = None
        ; grammar = Some grammar
        ; program = None
        ; resolve = None
        ; scopes
        ; excluded
        }
    , lazy (Discovery.alternatives ~grammar build scopes) ))
;;
