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

let place spell = function
  | Local key -> spell key
  | Attribute key -> key
;;

let declare spell spec pieces name =
  apply pieces [ "type", spec.scalar; "name", spell name ]
;;

let parameters spell spec (body : Program.t) =
  String.concat
    spec.parameter_sep
    (List.map (declare spell spec spec.parameter) body.parameters)
;;

let locals spell spec (body : Program.t) =
  String.concat "" (List.map (declare spell spec spec.local) body.locals)
;;

let commands spell spec (body : Program.t) =
  let rec expression = function
    | Number n -> Int64.to_string n
    | Read target -> place spell target
    | Binary (op, left, right) ->
      apply
        (List.assoc op spec.operators).emit
        [ "left", expression left; "right", expression right ]
    | Call (name, args) ->
      let args = String.concat spec.call_sep (List.map expression args) in
      apply spec.call [ "name", spell name; "args", args ]
  in
  let command = function
    | Assign (target, expr) ->
      apply spec.assign [ "target", place spell target; "value", expression expr ]
    | Return_value expr -> apply spec.return_value [ "value", expression expr ]
    | Exit name -> List.assoc name spec.exits
  in
  String.concat spec.statement_sep (List.map command body.commands)
;;
