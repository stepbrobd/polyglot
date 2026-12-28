open Polyglot
open Program

let place = function
  | Local name -> `Assoc [ "local", `String name ]
  | Attribute name -> `Assoc [ "attribute", `String name ]
;;

let program at names spec body =
  let access = function
    | Load (Attribute name as src) ->
      let a = List.assoc name spec.Schema.attributes in
      `Assoc [ "read", place src; "optional", `Bool a.optional ]
    | Load src -> `Assoc [ "read", place src ]
    | Invoke name -> `Assoc [ "call", `String name ]
    | Check_nonzero op ->
      `Assoc
        [ ( "requires"
          , `Assoc
              [ "nonzero", `Assoc [ "operator", `String op; "operand", `String "right" ] ]
          )
        ]
  in
  let statement cmd =
    let result =
      match cmd with
      | Assign (dst, _) -> "write", place dst
      | Return_value _ -> "return", `String spec.scalar
      | Exit key -> "decision", `String key
    in
    `Assoc [ "accesses", `List (List.map access (accesses spec cmd)); result ]
  in
  let strings xs = `List (List.map (fun x -> `String x) xs) in
  `Assoc
    [ "path", `String at
    ; "identifiers", `Assoc names
    ; "parameters", strings body.parameters
    ; "locals", strings body.locals
    ; "effects", `Assoc [ "direct", `List (List.map statement body.commands) ]
    ]
;;
