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
  ; resolve = None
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

let render ?(using = schema) value =
  let item = `Assoc [ "form", `String "file.wait"; "args", `Assoc [ "value", value ] ] in
  Document.decode using (`Assoc [ "scope", `String "file"; "items", `List [ item ] ])
  |> Result.map Polyglot_native.Render.document
;;

let branch tag xs = `Assoc [ tag, `List xs ]
let empty = branch "" []
let delay before value unit = branch "delay" [ before; `String value; `String unit ]

let alternatives () =
  let mixed item =
    let kind = Or_token { item; tokens = [ "default" ] } in
    let field = form ~origins:[ origin ] "wait" [ "value", kind ] [ Argument "value" ] in
    let identifier, grammar =
      match item with
      | Integer_expr _ -> Some { pattern = "[a-z]+"; quote = None }, None
      | _ -> None, candidate.grammar
    in
    let using =
      check
        { candidate with
          identifier
        ; grammar
        ; scopes = [ { id = "file"; forms = [ field ] } ]
        }
      |> ok
      |> Schema_json.encode
      |> Schema_json.decode
      |> ok
    in
    let output = render ~using in
    assert (output (`String "default") = Ok "default");
    assert (Result.is_error (output (`String "unknown")));
    output
  in
  let tree = mixed (Syntax "stmts") in
  assert (tree (delay empty "5" "ms") = Ok "wait 5 ms ;");
  let number = mixed (Integer_expr [ 1L, 4L ]) in
  assert (number (`Assoc [ "symbol", `String "maximum" ]) = Ok "maximum");
  assert (number (`Int 3) = Ok "3" && Result.is_error (number (`Int 5)))
;;

let identifiers () =
  let names grammar except =
    let label = Schema.identifier ~max_length:5 ~except () in
    let field = form ~origins:[ origin ] "name" [ "value", label ] [ Argument "value" ] in
    let scope = List.hd candidate.scopes in
    let identifier = Some { pattern = "[a-z]+"; quote = None } in
    check
      { candidate with
        grammar = Some grammar
      ; identifier
      ; scopes = [ { scope with forms = field :: scope.forms } ]
      }
  in
  let with_rule symbols =
    { grammar with rules = ("words", [ production symbols ]) :: rules }
  in
  let valid =
    names (with_rule [ "WAIT" ]) "words"
    |> ok
    |> Schema_json.encode
    |> Schema_json.decode
    |> ok
  in
  let accepted name =
    let item =
      `Assoc [ "form", `String "file.name"; "args", `Assoc [ "value", `String name ] ]
    in
    Result.is_ok
      (Document.decode
         valid
         (`Assoc [ "scope", `String "file"; "items", `List [ item ] ]))
  in
  assert (accepted "short" && not (accepted "longer" || accepted "wait"));
  assert (Result.is_error (names grammar "missing"));
  List.iter
    (fun rhs -> assert (Result.is_error (names (with_rule rhs) "words")))
    [ []; [ "$@" ]; [ "NUMBER" ]; [ "stmts" ]; [ "WAIT"; "WAIT" ] ]
;;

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
  let pattern s =
    { grammar with tokens = ("NUMBER", Pattern s) :: List.remove_assoc "NUMBER" tokens }
  in
  ignore (ok (check { candidate with grammar = Some (pattern "[^ ]+") }));
  List.iter
    (fun g ->
       if Result.is_ok (check { candidate with grammar = Some g })
       then Alcotest.fail "accepted invalid grammar")
    [ { grammar with tokens = ("WAIT", Fixed "new") :: tokens }
    ; { grammar with tokens = ("stmts", Fixed "new") :: tokens }
    ; { grammar with tokens = List.remove_assoc "UNIT" tokens }
    ; { grammar with tokens = ("OTHER", Pattern ".*") :: tokens }
    ; pattern "$a"
    ; pattern "x|\000"
    ; pattern "x|\255"
    ; { grammar with tokens = ("OTHER", Fixed "unused") :: tokens }
    ; { grammar with rules = [ "stmts", [] ] }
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
    let fixed =
      Schema.render_syntax schema ~at:"test" ~start:"stmts" tree
      |> List.filter_map (fun t ->
        if t.Schema.terminal = None then Some t.spelling else None)
    in
    render tree = Ok expected
    && fixed = List.concat_map (fun _ -> [ "wait"; ";" ]) statements
  in
  Test.make
    ~count:300
    ~name:"recursive occurrences preserve each token and its position"
    Gen.(list_size (int_bound 50) (pair (int_range 0 65535) (oneof_list [ "ms"; "s" ])))
    produce
;;

(* mark each finite subtree by whether it uses a particular rule occurrence *)
let pruning () =
  let module P = Polyglot_extracted.Derivation in
  let instances =
    List.concat_map
      (fun lhs ->
         List.mapi
           (fun tag rhs -> lhs, tag, rhs)
           [ []; [ "A" ]; [ "B" ]; [ "A"; "B" ]; [ "B"; "A" ]; [ "A"; "B" ] ])
      [ "A"; "B" ]
  in
  let possible rules target =
    let rec expand known =
      let step acc ((lhs, _, rhs) as row) =
        let holds flag k = List.mem (k, flag) known in
        let complete k = holds true k || holds false k in
        if not (List.for_all complete rhs)
        then acc
        else (
          let used = row = target || List.exists (holds true) rhs in
          let skipped = row <> target && List.for_all (holds false) rhs in
          let acc = if used then (lhs, true) :: acc else acc in
          if skipped then (lhs, false) :: acc else acc)
      in
      let next = List.sort_uniq compare (List.fold_left step known rules) in
      if next = known then List.mem ("A", true) known else expand next
    in
    expand []
  in
  let row (lhs, tag, rhs) = P.{ lhs; tag; body = List.map (fun k -> Slot k) rhs } in
  for mask = 0 to (1 lsl List.length instances) - 1 do
    let rules = List.filteri (fun i _ -> mask land (1 lsl i) <> 0) instances in
    let actual =
      Derivable.trim ~starts:[ "A" ] ~lexical:(Fun.const false) (List.map row rules)
    in
    let expected = List.map row (List.filter (possible rules) rules) in
    if actual <> expected
    then Alcotest.failf "grammar %x lost or added an alternative" mask
  done
;;

let () =
  Alcotest.run
    "derivations"
    [ ( "grammar"
      , [ Alcotest.test_case "bad trees and unreachable grammars" `Quick invalid
        ; Alcotest.test_case "tree and integer alternatives" `Quick alternatives
        ; Alcotest.test_case "reserved words and length limits" `Quick identifiers
        ; Alcotest.test_case "rooted occurrences in 4096 grammars" `Quick pruning
        ; QCheck_alcotest.to_alcotest ~rand:(Random.State.make [| 42 |]) yields
        ] )
    ]
;;
