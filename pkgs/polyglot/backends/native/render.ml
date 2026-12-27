open Polyglot
open Schema

let ipv4 s =
  let octet s =
    match int_of_string_opt s with
    | Some n -> n >= 0 && n <= 255 && string_of_int n = s
    | None -> false
  in
  let parts = String.split_on_char '.' s in
  List.length parts = 4 && List.for_all octet parts
;;

let rec argument visit schema body at kind value =
  let token expected valid =
    let s = Json.string at value in
    if not (valid s) then Json.mismatch at expected value;
    s
  in
  match kind with
  | Boolean { yes; no } ->
    (match value with
     | `Bool b -> if b then yes else no
     | _ -> Json.mismatch at "a boolean" value)
  | Integer ranges ->
    let n = Json.int64 at value in
    if not (List.exists (fun (lo, hi) -> lo <= n && n <= hi) ranges)
    then (
      let interval (lo, hi) = Printf.sprintf "[%Ld,%Ld]" lo hi in
      Json.mismatch at (String.concat " or " (List.map interval ranges)) value);
    Int64.to_string n
  | Enum tokens ->
    token ("one of " ^ String.concat ", " tokens) (fun s -> List.mem s tokens)
  | Word -> token "an unquoted word" Schema.word
  | Identifier { max_length } ->
    token
      (Printf.sprintf "an identifier of at most %d characters" max_length)
      (identifier ~max_length)
  | Named_choice { tokens; tag; prefix; max_length } ->
    (match value with
     | `String _ -> argument visit schema body at (Enum tokens) value
     | _ ->
       let get = Json.record at [ tag ] value in
       prefix
       ^ argument visit schema body (at ^ "." ^ tag) (Identifier { max_length }) (get tag))
  | Parameters -> (Lazy.force body).Syntax.parameters
  | Locals -> (Lazy.force body).Syntax.locals
  | Commands _ -> (Lazy.force body).Syntax.commands
  | Ipv4 -> token "an IPv4 address in dotted decimal" ipv4
  | Block name -> items visit schema (scope schema name) at value

and occurrence visit schema at (form : form) args =
  let defaults = Program.defaults form.args in
  let read = Json.record ~defaults at (List.map fst form.args) args in
  let body =
    lazy
      (match (data schema).program with
       | None -> Source.fail "%s needs a program specification" at
       | Some spec ->
         let body = Program.parse spec at form.args read in
         let names =
           List.filter_map
             (function
               | key, Identifier _ -> Some (key, read key)
               | _ -> None)
             form.args
         in
         visit at names spec body;
         Syntax.render spec body)
  in
  let slot key =
    argument visit schema body (at ^ "." ^ key) (List.assoc key form.args) (read key)
  in
  Syntax.template form.emit slot

and items visit schema spec at values =
  let seen = Hashtbl.create (List.length spec.forms) in
  let item i value =
    let at = Printf.sprintf "%s[%d]" at i in
    let read = Json.record at [ "form"; "args" ] value in
    let id = Json.string at (read "form") in
    match List.find_opt (fun form -> form_id spec form = id) spec.forms with
    | None -> Source.fail "%s has unknown form %S in scope %s" at id spec.id
    | Some form ->
      if form.cardinality = Optional && Hashtbl.mem seen id
      then Source.fail "%s repeats %s" at id;
      Hashtbl.replace seen id ();
      occurrence visit schema (at ^ "." ^ id) form (read "args")
  in
  Json.list at values |> List.mapi item |> String.concat "\n"
;;

let document ?(visit = fun _ _ _ _ -> ()) schema value =
  Source.protect (fun () ->
    let read = Json.record "values" [ "scope"; "items" ] value in
    let spec = scope schema (Json.string "scope" (read "scope")) in
    items visit schema spec "items" (read "items"))
;;
