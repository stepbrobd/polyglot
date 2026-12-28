open Polyglot
open Polyglot_bison

let string s = `String s

let catalog =
  Catalog.{ start = "grammar"; origin = (fun r -> r.physical); normalize = Fun.id }
;;

let alternatives ~grammar (build : Build.t) scopes =
  Catalog.alternatives
    catalog
    ~constructor:"root.file"
    ~outside:Build.outside
    ~grammar
    build.rules
    scopes
;;

let read dir =
  Source.protect (fun () ->
    let build = Build.read dir in
    let files = Source.files build.source in
    let words =
      match Source.protect (fun () -> Lexer.read build) with
      | Ok lexer ->
        Inventory.entry
          ~kind:"scanner"
          ~scope:"lexer"
          ~origins:[ lexer.scanner ]
          "dispatch"
          [ "sha256", string lexer.digest ]
        :: List.map
             (fun (token, (word, origin)) ->
                Inventory.entry
                  ~kind:"keyword"
                  ~scope:"lexer"
                  ~origins:[ origin ]
                  word
                  [ "token", string token ])
             lexer.keywords
      | Error reason ->
        [ Inventory.entry
            ~kind:"scanner"
            ~scope:"lexer"
            "keywords"
            [ "error", string reason ]
        ]
    in
    Inventory.make
      ~files
      ~host:"openntpd"
      ~version:build.version
      ~features:[]
      (List.map Inventory.file files
       @ Catalog.evidence catalog build.report build.parser build.rules
       @ words))
;;
