open Polyglot
open Schema

let ok = function
  | Ok x -> x
  | Error message -> Alcotest.fail message
;;

let origin = origin "grammar" 1

let tokens =
  [ "NUMBER", Pattern "[0-9]+"
  ; "UNIT", Choices [ "s"; "ms" ]
  ; "WAIT", Fixed "wait"
  ; "';'", Fixed ";"
  ; "$@", Fixed ""
  ]
;;

let production ?tag symbols =
  { tag = Option.value ~default:(String.concat " " symbols) tag; symbols; origin }
;;

let statement = production ~tag:"delay" [ "stmts"; "WAIT"; "$@"; "NUMBER"; "UNIT"; "';'" ]
let rules = [ "stmts", [ production []; statement ] ]
let grammar = { tokens; rules }

let candidate =
  { language = "schedule"
  ; version = "1"
  ; compiler = "test"
  ; url = None
  ; files = [ "grammar", Source.digest "" ]
  ; identifier = None
  ; grammar = Some grammar
  ; program = None
  ; root = "file"
  ; excluded = []
  ; scopes =
      [ { id = "file"
        ; forms =
            [ form
                ~origins:[ origin ]
                "wait"
                [ "value", Syntax "stmts" ]
                [ Argument "value" ]
            ]
        }
      ]
  }
;;

let schema = check candidate |> ok |> Schema_json.encode |> Schema_json.decode |> ok

let render value =
  let item = `Assoc [ "form", `String "file.wait"; "args", `Assoc [ "value", value ] ] in
  Document.decode schema (`Assoc [ "scope", `String "file"; "items", `List [ item ] ])
  |> Result.map Polyglot_native.Render.document
;;

let branch tag xs = `Assoc [ tag, `List xs ]
let empty = branch "" []
let delay before value unit = branch "delay" [ before; `String value; `String unit ]

let invalid () =
  let one = delay empty "5" "ms" in
  List.iter
    (fun value ->
       if Result.is_ok (render value)
       then Alcotest.failf "accepted %s" (Yojson.Safe.to_string value))
    [ `String "wait 5 ms;"
    ; `Assoc []
    ; branch "" [ empty ]
    ; branch "delay" []
    ; branch "wait" [ empty; `String "5"; `String "ms" ]
    ; branch "delay" [ empty; `String "5"; `String "ms"; empty ]
    ; branch "delay" [ empty; one; `String "s" ]
    ; delay empty "s" "5"
    ; delay empty "5" "hours"
    ; delay empty "01; wait 2" "s"
    ; delay (`String "5") "2" "ms"
    ];
  let loop = production [ "stmts" ] in
  List.iter
    (fun g ->
       if Result.is_ok (check { candidate with grammar = Some g })
       then Alcotest.fail "accepted invalid grammar")
    [ { grammar with tokens = ("WAIT", Fixed "new") :: tokens }
    ; { grammar with tokens = ("stmts", Fixed "new") :: tokens }
    ; { grammar with tokens = List.remove_assoc "UNIT" tokens }
    ; { grammar with tokens = ("OTHER", Pattern ".*") :: tokens }
    ; { grammar with rules = [ "stmts", [ statement; statement; production [] ] ] }
    ; { grammar with
        rules =
          [ ( "stmts"
            , [ { statement with origin = { origin with line = 0 } }; production [] ] )
          ]
      }
    ; { grammar with rules = ("unused", [ production [] ]) :: rules }
    ; { grammar with rules = [ "stmts", [ loop; statement ] ] }
    ]
;;

let yields =
  let open QCheck2 in
  let produce statements =
    let tree =
      List.fold_left (fun node (n, u) -> delay node (string_of_int n) u) empty statements
    in
    let expected =
      statements
      |> List.map (fun (n, u) -> Printf.sprintf "wait %d %s ;" n u)
      |> String.concat " "
    in
    render tree = Ok expected
  in
  Test.make
    ~count:300
    ~name:"recursive occurrences preserve each token and its position"
    Gen.(list_size (int_bound 50) (pair (int_range 0 65535) (oneof_list [ "ms"; "s" ])))
    produce
;;

let () =
  Alcotest.run
    "derivations"
    [ ( "grammar"
      , [ Alcotest.test_case "bad trees and unreachable grammars" `Quick invalid
        ; QCheck_alcotest.to_alcotest ~rand:(Random.State.make [| 42 |]) yields
        ] )
    ]
;;
