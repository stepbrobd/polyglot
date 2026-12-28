open Polyglot.Document

let rec document doc =
  let spell name = Option.get (Polyglot.Schema.spell doc.schema name) in
  String.concat "\n" (List.map (occurrence spell) doc.items)

and occurrence spell { form; args; _ } =
  let slot key =
    match List.assoc key args, List.assoc key form.args with
    | Omitted, _ -> ""
    | value, Optional_arg { prefix; suffix; _ } -> prefix ^ argument spell value ^ suffix
    | value, _ -> argument spell value
  in
  Syntax.template form.emit slot

and argument spell = function
  | Boolean { value; yes; no } -> if value then yes else no
  | Integer n -> Int64.to_string n
  | Quoted s -> "\"" ^ s ^ "\""
  | Token s -> s
  | Phrase words ->
    String.concat " " (List.map (fun x -> x.Polyglot.Schema.spelling) words)
  | Identifier s -> spell s
  | Block doc -> document doc
  | Variant item -> occurrence spell item
  | Series { entries; separator; terminator } ->
    String.concat
      separator
      (List.map (fun entry -> occurrence spell entry ^ terminator) entries)
  | Parameters { spec; body } -> Syntax.parameters spell spec body
  | Locals { spec; body } -> Syntax.locals spell spec body
  | Commands { spec; body } -> Syntax.commands spell spec body
  | Omitted -> ""
;;
