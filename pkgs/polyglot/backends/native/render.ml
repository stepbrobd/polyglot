open Polyglot
open Schema

let identifier = Re.Perl.compile_pat {|^[A-Za-z_][A-Za-z_0-9]*\z|}

let ipv4 s =
  let octet s =
    match int_of_string_opt s with
    | Some n -> n >= 0 && n <= 255 && string_of_int n = s
    | None -> false
  in
  let parts = String.split_on_char '.' s in
  List.length parts = 4 && List.for_all octet parts
;;

let rec argument schema at kind value =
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
    token (Printf.sprintf "an identifier of at most %d characters" max_length) (fun s ->
      String.length s <= max_length && Re.execp identifier s)
  | Ipv4 -> token "an IPv4 address in dotted decimal" ipv4
  | Block name -> items schema (scope schema name) at value

and occurrence schema at (form : form) args =
  let read = Json.record at (List.map fst form.args) args in
  let slot = function
    | Literal s -> s
    | Argument arg ->
      argument schema (at ^ "." ^ arg) (List.assoc arg form.args) (read arg)
  in
  String.concat "" (List.map slot form.emit)

and items schema spec at values =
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
      occurrence schema (at ^ "." ^ id) form (read "args")
  in
  Json.list at values |> List.mapi item |> String.concat "\n"
;;

let document schema value =
  Source.protect (fun () ->
    let read = Json.record "values" [ "scope"; "items" ] value in
    let spec = scope schema (Json.string "scope" (read "scope")) in
    items schema spec "items" (read "items"))
;;
