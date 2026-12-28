open Polyglot
open Schema

let dialect =
  let pair = [ Argument "type"; Literal " "; Argument "name" ] in
  { scalar = "num"
  ; minimum = 0L
  ; maximum = 9L
  ; operators =
      [ ( "ratio"
        , { emit = [ Argument "left"; Literal "/"; Argument "right" ]; nonzero = true } )
      ]
  ; attributes =
      [ "mark", { optional = true; writable = true }
      ; "seen", { optional = false; writable = false }
      ]
  ; parameter = pair
  ; parameter_sep = ", "
  ; local = pair @ [ Literal ";\n" ]
  ; assign = [ Argument "target"; Literal " := "; Argument "value"; Literal ";" ]
  ; return_value = [ Literal "yield "; Argument "value"; Literal ";" ]
  ; exits = [ "yes", "ok;" ]
  ; call = [ Argument "name"; Literal "("; Argument "args"; Literal ")" ]
  ; call_sep = "; "
  ; statement_sep = "\n"
  }
;;

let args = [ "inputs", Parameters; "scratch", Locals; "steps", Commands Return ]

let candidate ?(args = args) program =
  let fn =
    form
      ~origins:[ origin "grammar" 1 ]
      "fn"
      args
      [ Literal "("
      ; Argument "inputs"
      ; Literal ")\n"
      ; Argument "scratch"
      ; Argument "steps"
      ]
  in
  { language = "demo"
  ; version = "1"
  ; compiler = "test"
  ; url = None
  ; files = [ "grammar", Source.digest "" ]
  ; root = "config"
  ; identifier = Some { pattern = "[a-zA-Z_][a-zA-Z0-9_]{0,3}"; quote = None }
  ; grammar = None
  ; program
  ; resolve = None
  ; scopes = [ { id = "config"; forms = [ fn ] } ]
  ; excluded = []
  }
;;

let get = function
  | Ok x -> x
  | Error msg -> Alcotest.fail msg
;;

let rejects = function
  | Error _ -> ()
  | Ok _ -> Alcotest.fail "expected rejection"
;;

let schema =
  candidate (Some dialect)
  |> check
  |> get
  |> Schema_json.encode
  |> Schema_json.decode
  |> get
;;

let invariants () =
  Alcotest.(check bool) "wire round trip" true ((data schema).program = Some dialect);
  let bad p = rejects (check (candidate (Some p))) in
  bad { dialect with maximum = -1L };
  bad { dialect with assign = [ Argument "target"; Argument "target" ] };
  bad { dialect with attributes = [ "x!", snd (List.hd dialect.attributes) ] };
  bad { dialect with operators = [ "call", snd (List.hd dialect.operators) ] };
  bad { dialect with call = [ Argument "name" ] };
  rejects (check (candidate None));
  let roles x y z p =
    rejects (check (candidate ~args:[ "inputs", x; "scratch", y; "steps", z ] (Some p)))
  in
  roles Parameters Parameters (Commands Return) dialect;
  roles Parameters Locals Word dialect;
  roles Parameters Locals (Commands Decision) { dialect with exits = [] }
;;

let decode s =
  let args = Yojson.Safe.from_string s in
  let item = `Assoc [ "form", `String "config.fn"; "args", args ] in
  Document.decode schema (`Assoc [ "scope", `String "config"; "items", `List [ item ] ])
;;

let defaults () =
  let omitted = decode {|{"steps":[{"return":1}]}|} |> get in
  let explicit = decode {|{"inputs":[],"scratch":[],"steps":[{"return":1}]}|} |> get in
  let input doc = List.assoc "inputs" (List.hd doc.Document.items).args in
  (match input omitted, input explicit with
   | Document.Omitted, Parameters { body = { parameters = []; _ }; _ } -> ()
   | _ -> Alcotest.fail "lost distinction between missing and empty arguments");
  let print = Polyglot_native.Render.document in
  Alcotest.(check string) "same default syntax" (print omitted) (print explicit)
;;

let ordered () =
  let effects = ref [] in
  let visit item =
    Option.iter
      (fun ({ spec; body } : Document.program) ->
         effects := List.map (Program.accesses spec) body.commands :: !effects)
      (Document.program item)
  in
  let document =
    decode
      {|
    { "inputs": [{"name":"z","type":"num"},{"name":"a","type":"num"}],
      "scratch": [{"name":"d","type":"num"},{"name":"c","type":"num"}],
      "steps": [
        {"assign":["c",{"ratio":["a","z"]}]},
        {"assign":[{"attribute":"mark"},{"call":{"name":"f","args":["c",{"attribute":"seen"}]}}]},
        {"return":{"ratio":[{"attribute":"mark"},2]}} ] }
  |}
    |> get
  in
  Document.iter visit document;
  Alcotest.(check string)
    "render"
    "(num z, num a)\nnum d;\nnum c;\nc := a/z;\nmark := f(c; seen);\nyield mark/2;"
    (Polyglot_native.Render.document document);
  let open Program in
  Alcotest.(check bool)
    "direct reads, dynamic divisor and opaque call"
    true
    (!effects
     = [ [ [ Load (Local "a"); Load (Local "z"); Check_nonzero "ratio" ]
         ; [ Load (Local "c"); Load (Attribute "seen"); Invoke "f" ]
         ; [ Load (Attribute "mark") ]
         ]
       ])
;;

let invalid () =
  List.iter
    (fun s -> rejects (decode s))
    [ {|{"steps":[{"return":"x"}]}|}
    ; {|{"scratch":[{"name":"x","type":"num"},{"name":"x","type":"num"}],"steps":[{"return":1}]}|}
    ; {|{"steps":[{"assign":["x",2]},{"return":"x"}]}|}
    ; {|{"scratch":[{"name":"x","type":"num"}],"steps":[{"assign":["x","x"]},{"return":"x"}]}|}
    ; {|{"steps":[{"assign":[{"attribute":"seen"},1]},{"return":0}]}|}
    ; {|{"steps":[{"return":{"ratio":[2,0]}}]}|}
    ; {|{"steps":[{"return":10}]}|}
    ; {|{"steps":[{"return":-1}]}|}
    ; {|{"steps":[{"return":1},{"return":2}]}|}
    ; {|{"steps":[{"return":1,"return":2}]}|}
    ; {|{"steps":[{"return":{"call":{"name":"f","args":["x"]}}}]}|}
    ; {|{"steps":[{"return":{"attribute":"x"}}]}|}
    ; {|{"scratch":[{"name":"seen","type":"num"}],"steps":[{"return":1}]}|}
    ; {|{"inputs":[{"name":"x","type":"num"}],"scratch":[{"name":"x","type":"num"}],"steps":[{"return":"x"}]}|}
    ; {|{"steps":["yes"]}|}
    ; {|{"steps":[]}|}
    ]
;;

let () =
  let case label = Alcotest.test_case label `Quick in
  Alcotest.run
    "programs"
    [ ( "programs"
      , [ case "schema" invariants
        ; case "ordered effects" ordered
        ; case "omitted defaults" defaults
        ; case "invalid bodies" invalid
        ] )
    ]
;;
