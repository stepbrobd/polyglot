open Polyglot
open Schema
open Program

let template pieces lookup =
  let emit = function
    | Literal s -> s
    | Argument key -> lookup key
  in
  String.concat "" (List.map emit pieces)
;;

let apply pieces bindings = template pieces (fun key -> List.assoc key bindings)

let place = function
  | Local key | Attribute key -> key
;;

let declare spec pieces name = apply pieces [ "type", spec.scalar; "name", name ]

let parameters spec (body : Program.t) =
  String.concat
    spec.parameter_sep
    (List.map (declare spec spec.parameter) body.parameters)
;;

let locals spec (body : Program.t) =
  String.concat "" (List.map (declare spec spec.local) body.locals)
;;

let commands spec (body : Program.t) =
  let rec expression = function
    | Number n -> Int64.to_string n
    | Read target -> place target
    | Binary (op, left, right) ->
      apply
        (List.assoc op spec.operators).emit
        [ "left", expression left; "right", expression right ]
    | Call (name, args) ->
      let args = String.concat spec.call_sep (List.map expression args) in
      apply spec.call [ "name", name; "args", args ]
  in
  let command = function
    | Assign (target, expr) ->
      apply spec.assign [ "target", place target; "value", expression expr ]
    | Return_value expr -> apply spec.return_value [ "value", expression expr ]
    | Exit name -> List.assoc name spec.exits
  in
  String.concat spec.statement_sep (List.map command body.commands)
;;
