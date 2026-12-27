open Polyglot.Document

let rec document doc =
  let item { form; args; _ } =
    let slot key =
      match List.assoc key args, List.assoc key form.args with
      | Omitted, _ -> ""
      | value, Optional_arg { prefix; _ } -> prefix ^ argument value
      | value, _ -> argument value
    in
    Syntax.template form.emit slot
  in
  String.concat "\n" (List.map item doc.items)

and argument = function
  | Boolean { value; yes; no } -> if value then yes else no
  | Integer n -> Int64.to_string n
  | Quoted s -> "\"" ^ s ^ "\""
  | Token s | Identifier s -> s
  | Reference { prefix; name; _ } -> prefix ^ name
  | Block doc -> document doc
  | Parameters { spec; body } -> Syntax.parameters spec body
  | Locals { spec; body } -> Syntax.locals spec body
  | Commands { spec; body } -> Syntax.commands spec body
  | Omitted -> ""
;;
