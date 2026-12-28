open Polyglot.Document

let rec document doc = String.concat "\n" (List.map occurrence doc.items)

and occurrence { form; args; _ } =
  let slot key =
    match List.assoc key args, List.assoc key form.args with
    | Omitted, _ -> ""
    | value, Optional_arg { prefix; suffix; _ } -> prefix ^ argument value ^ suffix
    | value, _ -> argument value
  in
  Syntax.template form.emit slot

and argument = function
  | Boolean { value; yes; no } -> if value then yes else no
  | Integer n -> Int64.to_string n
  | Quoted s -> "\"" ^ s ^ "\""
  | Token s | Identifier s -> s
  | Reference { prefix; name; _ } -> prefix ^ name
  | Block doc -> document doc
  | Variant item -> occurrence item
  | Series { entries; separator; terminator } ->
    String.concat
      separator
      (List.map (fun entry -> occurrence entry ^ terminator) entries)
  | Parameters { spec; body } -> Syntax.parameters spec body
  | Locals { spec; body } -> Syntax.locals spec body
  | Commands { spec; body } -> Syntax.commands spec body
  | Omitted -> ""
;;
