open Polyglot
open Schema

let path = "grammar.txt"
let source = origin ~column:4 ~last:2 path 1
let docs = { text = "Limits"; anchor = "limits"; origin = source; relation = Direct }

let limits =
  form
    ~origins:[ source ]
    ~docs
    ~assigns:"rate_limits"
    ~review:"Use the literal subset."
    "limits"
    [ "min", Integer [ 0L, 0L; 3L, 65535L ]; "max", Integer [ 0L, Int64.max_int ] ]
    [ Literal "limits "; Argument "max"; Literal " "; Argument "min"; Literal ";" ]
;;

let root = { id = "config"; forms = [ limits ] }

let candidate =
  { language = "test"
  ; version = "1"
  ; compiler = "test"
  ; url = None
  ; files = [ path, Source.digest "example\n" ]
  ; root = root.id
  ; identifier = None
  ; grammar = None
  ; resolve = None
  ; scopes = [ root ]
  ; excluded =
      [ { scope = root.id
        ; count = 1
        ; name = "other"
        ; reason = "unknown syntax"
        ; origin = source
        }
      ]
  }
;;

let ok = function
  | Ok x -> x
  | Error msg -> Alcotest.fail msg
;;

let rejects msg = function
  | Error e when String.includes ~affix:msg e -> ()
  | Error e -> Alcotest.failf "expected %S, got %S" msg e
  | Ok _ -> Alcotest.failf "expected rejection for %S" msg
;;

let test_candidate () =
  let invalid msg f =
    rejects msg (check { candidate with scopes = [ { root with forms = [ f ] } ] })
  in
  let identifier = Some { pattern = "[a-z]+"; quote = None } in
  rejects "unused identifier syntax" (check { candidate with identifier });
  rejects "duplicate scope" (check { candidate with scopes = [ root; root ] });
  rejects
    "duplicate config form"
    (check { candidate with scopes = [ { root with forms = [ limits; limits ] } ] });
  rejects "unknown scope" (check { candidate with root = "not-here" });
  rejects
    "both selected and excluded"
    (check
       { candidate with
         excluded =
           [ { scope = root.id
             ; count = 1
             ; name = "limits"
             ; reason = "unknown"
             ; origin = source
             }
           ]
       });
  rejects "SHA-256" (check { candidate with files = [ path, "0" ] });
  rejects
    "relative source"
    (check { candidate with files = [ "../other", Source.digest "" ] });
  invalid "invalid source" { limits with origins = [ origin "missing" 10 ] };
  invalid "invalid source" { limits with origins = [ origin ~column:0 path 1 ] };
  let excluded = List.map (fun e -> { e with count = 0 }) candidate.excluded in
  rejects "invalid exclusion count" (check { candidate with excluded });
  invalid
    "invalid source"
    { limits with docs = Some { docs with origin = origin path 0 } };
  invalid "assignment" { limits with assigns = Some "invalid.field" };
  invalid "assignment" { limits with identity = Some "min" };
  invalid "identity" { limits with identity = Some "min"; assigns = None };
  invalid "identity" { limits with identity = Some "missing"; assigns = None };
  invalid "duplicate" { limits with args = [ "a", Word; "a", Word ] };
  List.iter
    (fun emit -> invalid "each argument once" { limits with emit })
    [ [ Argument "min" ]
    ; [ Argument "max"; Argument "max" ]
    ; [ Argument "max"; Argument "bad" ]
    ];
  let kind msg kind = invalid msg { limits with args = [ "min", kind; "max", Word ] } in
  kind "duplicate" (Enum [ "one"; "one" ]);
  kind "duplicate" (Boolean { yes = "a"; no = "a" });
  kind "invalid tokens" (Enum [ ";" ]);
  let optional item = optional ~prefix:" on " item in
  kind "optional value" (optional (Block "absent"));
  kind "optional value" (optional (optional Word));
  kind "no interval" (optional (Integer []));
  kind "argument prefix" (Schema.optional ~prefix:"\000" Word);
  kind "argument suffix" (Schema.optional ~suffix:"\000" Word);
  kind "no interval" (Integer []);
  let alternative item tokens = Or_token { item; tokens } in
  kind
    "overlapping token"
    (Or_token { item = Schema.address ~prefix:Compact (); tokens = [ "192.0.2.1" ] });
  kind "only for IPv4" (Schema.address ~family:V6 ~prefix:Compact ());
  kind "does not allow zones" (Schema.address ~family:V4 ~zone:true ());
  kind "invalid alternatives" (alternative (Schema.address ()) []);
  kind "invalid alternatives" (alternative (Schema.address ()) [ "*;" ]);
  kind "overlapping" (alternative (Schema.address ()) [ "192.0.2.1" ]);
  kind "overlapping" (alternative (Integer [ 0L, 3L ]) [ "1" ]);
  kind "overlapping" (alternative (Or_symbol (Integer [ 0L, 3L ])) [ "1" ]);
  kind
    "missing identifier syntax"
    (alternative (Or_symbol (Integer [ 0L, 3L ])) [ "off" ]);
  kind "overlapping" (alternative (Lexeme "[a-z]+") [ "default" ]);
  kind "duplicate" (alternative (Boolean { yes = "yes"; no = "no" }) [ "yes" ]);
  kind "token alternatives" (alternative Word [ "different" ]);
  kind "requires an integer or text" (Or_symbol Word);
  kind "reversed" (Integer [ 3L, 1L ]);
  kind "overlapping" (Integer [ 1L, 5L; 5L, 7L ]);
  kind "invalid identifier limit" (Schema.identifier ~max_length:0 ());
  kind "missing identifier syntax" (Schema.identifier ());
  let symbol targets = Symbol targets in
  kind "no symbol targets" (symbol []);
  kind "missing declaration" (optional (symbol [ "config.limits" ]));
  kind "duplicate" (symbol [ "foo.bar"; "foo.bar" ]);
  kind "unknown scope" (Block "absent");
  kind "unknown scope" (optional (alternative (Variant "absent") [ "off" ]));
  let block name id =
    form name ~origins:[ source ] [ "value", Block id ] [ Argument "value" ]
  in
  ignore
    (ok
       (check
          { candidate with scopes = [ { root with forms = [ block "nest" root.id ] } ] }));
  rejects
    "cyclic"
    (check
       { candidate with
         scopes =
           [ { root with forms = [ block "step" "step" ] }
           ; { id = "step"; forms = [ block "back" root.id ] }
           ]
       });
  kind "invalid list punctuation" (Schema.series "items");
  List.iter
    (fun (min, max) ->
       kind "invalid list bounds" (Schema.series ~separator:" " ~min ?max "items"))
    [ -1, None; 0, Some 0; 3, Some 2 ];
  kind "duplicate" (Enum [ "same=strict"; "same=strict" ]);
  List.iter (fun token -> kind "invalid tokens" (Enum [ token ])) [ "="; "same="; "=a" ];
  let loop =
    form "loop" ~origins:[ source ] [ "value", Variant root.id ] [ Argument "value" ]
  in
  invalid "unproductive variant" loop;
  invalid
    "unproductive variant"
    { loop with
      args = [ "name", Word; "child", Variant root.id ]
    ; emit = [ Argument "name"; Argument "child" ]
    };
  invalid "cannot be a variant" { loop with cardinality = Many }
;;

let schema = ok (check candidate)
let json = Schema_json.encode schema

let round_trip () =
  let rec shuffle : Json.t -> Json.t = function
    | `Assoc xs -> `Assoc (List.rev_map (fun (k, v) -> k, shuffle v) xs)
    | `List xs -> `List (List.map shuffle xs)
    | v -> v
  in
  let bytes = Json.encode json in
  let reloaded = Yojson.Safe.from_string bytes |> shuffle |> Schema_json.decode |> ok in
  Alcotest.(check string)
    "canonical field order"
    bytes
    (Json.encode (Schema_json.encode reloaded));
  Alcotest.(check bool)
    "same evidence, arguments and template"
    true
    (data reloaded = candidate)
;;

let test_wire () =
  let rec change key f : Json.t -> Json.t = function
    | `Assoc xs ->
      `Assoc (List.map (fun (k, v) -> k, if k = key then f v else change key f v) xs)
    | `List xs -> `List (List.map (change key f) xs)
    | v -> v
  in
  let invalid msg v = rejects msg (Schema_json.decode v) in
  let set name value = change name (Fun.const value) json in
  invalid "unsupported schema format" (set "format" (`Int 0));
  invalid
    "unknown field"
    (change
       "config"
       (function
         | `List [ `Assoc f ] -> `List [ `Assoc (("id", `String "config.other") :: f) ]
         | v -> v)
       json);
  invalid "argument reference" (set "emit" (`List [ `Assoc [ "call", `String "x" ] ]));
  List.iter
    (fun k -> invalid "must omit" (set k `Null))
    [ "docs"; "review"; "assigns"; "last"; "column" ];
  invalid "unknown kind" (set "kind" (`String "unknown"));
  invalid "argument once" (set "arg" (`String "min"));
  invalid
    "signed 64-bit"
    (set "ranges" (`List [ `List [ `Int 0; `Intlit "9223372036854775808" ] ]));
  let extra field =
    change
      "docs"
      (function
        | `Assoc fields -> `Assoc ((field, `Null) :: fields)
        | other -> other)
      json
  in
  invalid "unknown field" (extra "other");
  invalid "duplicate field" (extra "text")
;;

let () =
  Alcotest.run
    "schema"
    [ "checks", [ Alcotest.test_case "evidence and forms" `Quick test_candidate ]
    ; ( "wire"
      , [ Alcotest.test_case "canonical round trip" `Quick round_trip
        ; Alcotest.test_case "malformed artifact" `Quick test_wire
        ] )
    ]
;;
