open Polyglot
open Program

let place = function
  | Local name -> `Assoc [ "local", `String name ]
  | Attribute name -> `Assoc [ "attribute", `String name ]
;;

let direct spec body =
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
  `Assoc [ "direct", `List (List.map statement body.commands) ]
;;

let program signature (entry : Document.occurrence) =
  let name = function
    | key, Document.Identifier s -> Some (key, `String s)
    | _ -> None
  in
  let strings xs = `List (List.map (fun x -> `String x) xs) in
  let report parameters locals effects =
    `Assoc
      [ "path", `String entry.at
      ; "identifiers", `Assoc (List.filter_map name entry.args)
      ; "parameters", strings parameters
      ; "locals", strings locals
      ; "effects", effects
      ]
  in
  match Document.program entry with
  | Some { spec; body } -> Some (report body.parameters body.locals (direct spec body))
  | None ->
    Option.map
      (fun (args, vars) ->
         report
           args
           vars
           (`Assoc [ "state", `String "unknown"; "reason", `String "syntax" ]))
      (signature entry)
;;
