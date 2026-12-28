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
let grammar = { tokens; rules; signatures = []; text = None }

let candidate =
  { language = "schedule"
  ; version = "1"
  ; compiler = "test"
  ; url = None
  ; files = [ "grammar", Source.digest "" ]
  ; identifier = None
  ; grammar = Some grammar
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
      | Or_symbol _ -> Some { pattern = "[a-z]+"; quote = None }, None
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
  let number = mixed (Or_symbol (Integer [ 1L, 4L ])) in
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

let text =
  { string = "\"[^\"\n]*\""
  ; comment = "#[^\n]*\n|/[*]([^*]|[*]+[^*/])*[*]+/"
  ; stop = "[\"#]|/[*]|include[ \t]*\""
  ; word = None
  ; terminator = None
  }
;;

let native () =
  let alternatives =
    [ production []
    ; statement
    ; production ~tag:"group" [ "stmts"; "'{'"; "stmts"; "'}'" ]
    ]
  in
  let limit = [ production [ "NUMBER" ]; production [ "'{'"; "stmts"; "'}'" ] ] in
  let tokens = ("'{'", Fixed "{") :: ("'}'", Fixed "}") :: tokens in
  let using start =
    let field =
      form ~origins:[ origin ] "wait" [ "value", Syntax start ] [ Argument "value" ]
    in
    let limit = [ "limit", limit ] in
    check
      { candidate with
        grammar =
          Some
            { tokens
            ; rules = ("stmts", alternatives) :: (if start = "limit" then limit else [])
            ; signatures = []
            ; text = Some text
            }
      ; scopes = [ { id = "file"; forms = [ field ] } ]
      }
    |> ok
    |> Schema_json.encode
    |> Schema_json.decode
    |> ok
  in
  let statements = using "stmts" in
  let limit = using "limit" in
  let same using value =
    assert (render ~using (`String value) = Ok value);
    assert (Result.is_error (render (`String value)))
  in
  List.iter
    (same statements)
    [ "wait 5 ms;"; "wait # }\n 5 ms;"; "{ wait 5 ms; }"; "\"{\";" ];
  assert (
    render ~using:statements (delay (`String "wait 1 s;") "5" "ms")
    = Ok "wait 1 s; wait 5 ms ;");
  (* a token still needs its own spelling *)
  assert (Result.is_error (render ~using:statements (delay empty "5 ms; wait 6" "ms")));
  (* the rule has a separator only inside braces *)
  same limit "{ wait 5 ms; }";
  assert (Result.is_error (render ~using:limit (`String "5; wait 5 ms")));
  List.iter
    (fun value -> assert (Result.is_error (render ~using:statements (`String value))))
    [ ""; "\n"; "}{"; "{"; "\""; "# open"; "/* open"; "include \"file\";"; "\"a\nb\"" ]
;;

(* a language of lines has native text only in lists *)
let lines () =
  let text word =
    Some
      { string = "\"[^\"]*\""
      ; comment = "#[^\n]*"
      ; stop = "[$]"
      ; word
      ; terminator = None
      }
  in
  let using ?(text = text (Some "[a-z{}]+")) kind =
    let field = form ~origins:[ origin ] "wait" [ "value", kind ] [ Argument "value" ] in
    let step = form ~origins:[ origin ] "step" [ "value", Word ] [ Argument "value" ] in
    let tree = form ~origins:[ origin ] "tree" [ "value", Syntax "stmts" ] in
    check
      { candidate with
        grammar = Some { grammar with text }
      ; scopes =
          [ { id = "file"; forms = [ field; tree [ Argument "value" ] ] }
          ; { id = "step"; forms = [ step ] }
          ]
      }
  in
  let body = series ~separator:"\n" ~text:true "step" in
  let language = using body |> ok |> Schema_json.encode |> Schema_json.decode |> ok in
  let render value = render ~using:language (`List [ value ]) in
  List.iter
    (fun s -> assert (render (`String s) = Ok s))
    [ "a b"; "a {\n b \"} {\" # }\n}"; "# a }\nb"; "a \\\n b" ];
  List.iter
    (fun s -> assert (Result.is_error (render (`String s))))
    [ ""; "# a"; "{\na\n}"; "{} a"; "a {"; "a\n}\nb {\n"; "a \"b"; "a $"; "a \\"; "A" ];
  let step =
    `Assoc [ "form", `String "step.step"; "args", `Assoc [ "value", `String "a" ] ]
  in
  assert (render step = Ok "a");
  (* the plan keeps the tag of an entry that could be a string itself *)
  let plan = ok (Polyglot_nix.Plan.make language) in
  assert ((Polyglot_nix.Plan.find plan "step.step").inline = None);
  let refused = [ using ~text:(text None) body; using (series ~separator:"\n" "step") ] in
  assert (List.for_all Result.is_error refused)
;;

(* a language whose statements end with a token or a block, and whose words can be any text *)
let statements () =
  let native word =
    Some
      { string = {|"([^"\\]|\\.)*"|}
      ; comment = "#[^\n]*"
      ; stop = "[$]"
      ; word
      ; terminator = Some ";"
      }
  in
  let using word =
    let form = form ~origins:[ origin ] in
    let quoted = Text "[a-z]+" in
    let entry = form "word" [ "value", quoted ] [ Argument "value" ] in
    let words = series ~separator:" " ~min:1 ~max:2 "word" in
    let wait = form "wait" [ "value", words ] [ Argument "value"; Literal ";" ] in
    let body = series ~separator:" " ~text:true "word" in
    let text = form "text" [ "value", body ] [ Argument "value" ] in
    let nested =
      form
        ~identity:"name"
        ~cardinality:Many
        "nested"
        [ "name", quoted; "body", Block "file" ]
        [ Argument "name"; Literal " { "; Argument "body"; Literal " }" ]
    in
    check
      { candidate with
        grammar = Some { tokens = []; rules = []; signatures = []; text = native word }
      ; scopes =
          [ { id = "file"; forms = [ wait; text; nested ] }
          ; { id = "word"; forms = [ entry ] }
          ]
      }
  in
  let language =
    using (Some "[a-z0-9]+") |> ok |> Schema_json.encode |> Schema_json.decode |> ok
  in
  let item form args = `Assoc [ "form", `String ("file." ^ form); "args", `Assoc args ] in
  let render item =
    Document.decode language (`Assoc [ "scope", `String "file"; "items", `List [ item ] ])
    |> Result.map Polyglot_native.Render.document
  in
  let text s = render (item "text" [ "value", `List [ `String s ] ]) in
  List.iter
    (fun s -> assert (text s = Ok s))
    [ "a b;"; "a\n b;"; "a { b; }"; "a { } # note"; "a \"} \\\" ;\";"; "# ;\na;" ];
  List.iter
    (fun s -> assert (Result.is_error (text s)))
    [ ""
    ; "# a"
    ; ";"
    ; "a"
    ; "a; }"
    ; "a { b }"
    ; "{ a; }"
    ; "a { b;"
    ; "a \"b\"c;"
    ; "a $;"
    ; "A;"
    ];
  let word s =
    `Assoc [ "form", `String "word.word"; "args", `Assoc [ "value", `String s ] ]
  in
  let wait words = item "wait" [ "value", `List (List.map word words) ] in
  assert (render (wait [ "a"; "a \\ \"b\";" ]) = Ok {|a "a \\ \"b\";";|});
  assert (render (wait [ "" ]) = Ok {|"";|});
  List.iter
    (fun words -> assert (Result.is_error (render (wait words))))
    [ []; [ "a"; "b"; "c" ]; [ "\000" ] ];
  let nested name items = item "nested" [ "name", `String name; "body", `List items ] in
  assert (
    render (nested "a" [ nested "b c" [ wait [ "d" ] ] ]) = Ok {|a { "b c" { d; } }|});
  assert (Result.is_error (using None))
;;

(* follow the scanner one character at a time *)
let enclosed ~derives ~closes ~whole text =
  let n = String.length text in
  let at i s = i + String.length s <= n && String.sub text i (String.length s) = s in
  let rec find i s = if i >= n then None else if at i s then Some i else find (i + 1) s in
  let rec opens i =
    i >= n || text.[i] = '"' || ((text.[i] = ' ' || text.[i] = '\t') && opens (i + 1))
  in
  let rec scan i depth ending =
    let hidden close =
      match find (i + String.length close) close with
      | Some j -> scan (j + String.length close) depth ending
      | None -> false
    in
    let word i = scan i depth `Word in
    if i >= n
    then
      depth = 0
      && (List.mem ending [ `Block; `Separator ] || (ending = `Word && not closes))
    else (
      match text.[i] with
      | ' ' | '\t' | '\n' -> scan (i + 1) depth ending
      | '#' -> hidden "\n"
      | '/' when at i "/*" -> hidden "*/"
      | ';' when depth = 0 && ending = `Block && derives ';' -> scan (i + 1) 0 `Separator
      | _ when depth = 0 && (not whole) && List.mem ending [ `Block; `Separator ] -> false
      | '"' ->
        (match find (i + 1) "\"", find (i + 1) "\n" with
         | Some j, Some k when k < j -> false
         | Some j, _ -> word (j + 1)
         | None, _ -> false)
      | 'i' when at i "include" && opens (i + 7) -> false
      | '{' when depth = 0 && not (derives '{') -> false
      | '(' | '[' | '{' -> scan (i + 1) (depth + 1) `Word
      | (')' | ']' | '}') when depth = 0 -> false
      | '}' when depth = 1 -> scan (i + 1) 0 `Block
      | ')' | ']' | '}' -> scan (i + 1) (depth - 1) `Word
      | (',' | ';') when depth > 0 -> word (i + 1)
      | (',' | ';') as c ->
        derives c && scan (i + 1) 0 (if c = ';' then `Separator else `Word)
      | _ -> word (i + 1))
  in
  scan 0 0 `Blank
;;

let isolation =
  let open QCheck2 in
  let check =
    Lexical.enclosed ~string:text.string ~comment:text.comment ~stop:text.stop
  in
  let piece =
    Gen.oneof_list
      [ "{"
      ; "}"
      ; "("
      ; ")"
      ; "["
      ; "]"
      ; ","
      ; ";"
      ; "\""
      ; "#"
      ; "\n"
      ; "/"
      ; "*"
      ; "/*"
      ; "*/"
      ; "include"
      ; " "
      ; "x"
      ; "{ x; }"
      ; "[ x ]"
      ]
  in
  Test.make
    ~count:20000
    ~name:"native text agrees with a scanner"
    ~print:Print.(pair (list string) string)
    Gen.(
      pair
        (map
           (List.filter_map Fun.id)
           (flatten_list
              (List.map (fun s -> option (pure s)) [ "{"; ","; ";"; "closes"; "whole" ])))
        (map (String.concat "") (list_size (int_bound 12) piece)))
    (fun (flags, text) ->
       let has s = List.mem s flags in
       let closes = has "closes"
       and whole = has "whole" in
       check ~derives:has ~closes ~whole text
       = enclosed ~derives:(fun c -> has (String.make 1 c)) ~closes ~whole text)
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
        if t.Schema.symbol = None then Some t.spelling else None)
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

let signatures () =
  let types ?result symbol tag args = { symbol; tag; args; result; origin } in
  let attempt signatures =
    check { candidate with grammar = Some { grammar with signatures } }
  in
  let delay = types "stmts" "delay" [ None; Some "int"; None ] in
  let seconds = types ~result:"int" "UNIT" "s" [ None ] in
  let overload = types "UNIT" "s" [ Some "time" ] in
  let stated = [ delay; seconds; overload ] in
  let saved = attempt stated |> ok |> Schema_json.encode |> Schema_json.decode |> ok in
  assert (Option.map (fun g -> g.signatures) (data saved).grammar = Some stated);
  let inventory schema = ok (Inventory.of_schema schema) in
  let difference = Inventory.diff (inventory schema) (inventory saved) |> ok in
  let added =
    Json.list "added" (Json.get "diff" (Json.fields "diff" difference) "added")
  in
  Alcotest.(check int) "one entry for each tag" 2 (List.length added);
  List.iter
    (fun signatures -> assert (Result.is_error (attempt signatures)))
    [ [ types "stmts" "delay" [ Some "int" ] ]
    ; [ types "stmts" "missing" [ Some "int" ] ]
    ; [ types "stmts" "delay" [ None; None; None ] ]
    ; [ types "stmts" "delay" [ None; Some "any"; None ] ]
    ; [ types ~result:"" "stmts" "delay" [ None; None; None ] ]
    ; [ types "UNIT" "h" [ Some "int" ] ]
    ; [ types ~result:"int" "UNIT" "s" [] ]
    ; [ types "NUMBER" "5" [ Some "int" ] ]
    ; [ delay; types ~result:"int" "stmts" "delay" [ None; None; None ] ]
    ; [ seconds; seconds ]
    ; [ { delay with origin = Schema.origin "absent" 1 } ]
    ]
;;

let () =
  Alcotest.run
    "derivations"
    [ ( "grammar"
      , [ Alcotest.test_case "bad trees and unreachable grammars" `Quick invalid
        ; Alcotest.test_case "tree and integer alternatives" `Quick alternatives
        ; Alcotest.test_case "native text" `Quick native
        ; Alcotest.test_case "native lines" `Quick lines
        ; Alcotest.test_case "native statements" `Quick statements
        ; Alcotest.test_case "stated types" `Quick signatures
        ; QCheck_alcotest.to_alcotest ~rand:(Random.State.make [| 7 |]) isolation
        ; Alcotest.test_case "reserved words and length limits" `Quick identifiers
        ; Alcotest.test_case "rooted occurrences in 4096 grammars" `Quick pruning
        ; QCheck_alcotest.to_alcotest ~rand:(Random.State.make [| 42 |]) yields
        ] )
    ]
;;
