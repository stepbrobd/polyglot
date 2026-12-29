type t =
  { schema : Schema.t
  ; scope : Schema.scope
  ; items : occurrence list
  }

and occurrence =
  { at : string
  ; form : Schema.form
  ; args : (string * value) list
  }

and value =
  | Boolean of
      { value : bool
      ; yes : string
      ; no : string
      }
  | Integer of int64
  | Quoted of string
  | Token of string
  | Phrase of Schema.lexeme list
  | Identifier of string
  | Block of t
  | Variant of occurrence
  | Series of
      { entries : entry list
      ; separator : string
      ; terminator : string
      }
  | Omitted

and entry =
  | Entry of occurrence
  | Native of string

let token at expected valid value =
  let s = Json.string at value in
  if not (valid s) then Json.mismatch at expected value;
  s
;;

let identifier ?max_length ?except schema at =
  token at "an identifier" (fun s ->
    Option.fold ~none:true ~some:(fun limit -> String.length s <= limit) max_length
    && Option.is_some (Schema.spell ?except schema s))
;;

let integer at ranges value =
  let n = Json.int64 at value in
  if not (List.exists (fun (lo, hi) -> lo <= n && n <= hi) ranges)
  then (
    let interval (lo, hi) = Printf.sprintf "[%Ld,%Ld]" lo hi in
    Json.mismatch at (String.concat " or " (List.map interval ranges)) value);
  Integer n
;;

let rec argument ?(whole = false) schema at (kind : Schema.kind) value =
  match kind with
  | Optional_arg { item; _ } -> argument schema at item value
  | Or_token { item; tokens } ->
    (match value with
     | `String s when List.mem s tokens -> Token s
     | _ -> argument schema at item value)
  | Boolean { yes; no } -> Boolean { value = Json.bool at value; yes; no }
  | Integer ranges -> integer at ranges value
  | Or_symbol item ->
    (match value with
     | `Assoc _ ->
       let get = Json.record at [ "symbol" ] value in
       Identifier (identifier schema (at ^ ".symbol") (get "symbol"))
     | _ -> argument schema at item value)
  | Quoted { min_length; max_length; forbid } ->
    let valid s =
      let n = String.length s in
      min_length <= n
      && n <= max_length
      && not (String.exists (String.contains ("\"\n\r" ^ forbid)) s)
    in
    let expected =
      Printf.sprintf
        "single-line text of %d to %d bytes without %S"
        min_length
        max_length
        ("\"" ^ forbid)
    in
    Quoted (token at expected valid value)
  | Enum tokens ->
    Token
      (token
         at
         ("one of " ^ String.concat ", " tokens)
         (fun s -> List.mem s tokens)
         value)
  | Lexeme pattern ->
    Token (token at ("a token matching " ^ pattern) (Lexical.compile pattern) value)
  | Escaped bare ->
    let s = Json.string at value in
    if Lexical.escaped s
    then Quoted (Lexical.quote s)
    else if Option.fold ~none:false ~some:(fun pattern -> Lexical.compile pattern s) bare
    then Token s
    else Json.mismatch at "escapable text" value
  | Text bare ->
    let s = Json.string at value in
    if String.contains s '\000' then Json.mismatch at "text without a zero byte" value;
    if Lexical.compile bare s then Token s else Quoted (Lexical.escape s)
  | Braced ->
    Token ("{" ^ token at "text with balanced braces" Lexical.balanced value ^ "}")
  | Word -> Token (token at "an unquoted word" Schema.word value)
  | Identifier { max_length; except } ->
    Identifier (identifier ?max_length ?except schema at value)
  | Symbol _ -> Identifier (identifier schema at value)
  | Ip { family; prefix; zone } ->
    let expected =
      match family, prefix with
      | _, Some _ -> "an IP address or network prefix"
      | V4, _ -> "an IPv4 address in dotted decimal"
      | V6, _ -> "an IPv6 address"
      | Both, _ -> "an IPv4 or IPv6 address"
    in
    let address = token at expected (Lexical.address ~family ~prefix ~zone) value in
    (* A failed interface lookup must not turn a network into an ACL name. *)
    Token
      (match prefix, String.split_first ~sep:"%" address with
       | Some _, Some (_, id)
         when (not (Char.Ascii.is_digit id.[0])) && not (String.contains id '/') ->
         address ^ "/128"
       | _ -> address)
  | Syntax start -> Phrase (Schema.render_syntax schema ~whole ~at ~start value)
  | Variant scope -> Variant (select schema (Schema.scope schema scope) at value)
  | Series { scope; separator; terminator; text; min; max; _ } ->
    let scope = Schema.scope schema scope in
    let values = Json.list at value in
    let size = List.length values in
    if size < min || Option.fold ~none:false ~some:(fun max -> size > max) max
    then Source.fail "%s has %d entries, outside its bounds" at size;
    let read i value =
      let at = Printf.sprintf "%s[%d]" at i in
      match value, Schema.lines schema with
      | `String s, Some complete when text ->
        if complete s
        then Native s
        else Source.fail "%s: native text must hold complete statements" at
      | _ -> Entry (select ~listed:true schema scope at value)
    in
    Series { entries = List.mapi read values; separator; terminator }
  | Block name -> Block (items schema (Schema.scope schema name) at value)

and occurrence ?(listed = false) schema at (form : Schema.form) args =
  (* the argument is a complete statement, which others can follow *)
  let whole =
    match form.args, form.emit with
    | [ _ ], Argument _ :: _ -> listed || form.cardinality = Many
    | _ -> false
  in
  let optional = function
    | key, Schema.Optional_arg _ -> Some (key, `Null)
    | _ -> None
  in
  let defaults = List.filter_map optional form.args in
  let read = Json.record ~defaults at (List.map fst form.args) args in
  let slot (key, kind) =
    match args with
    | `Assoc fields when not (List.mem_assoc key fields) -> key, Omitted
    | _ -> key, argument ~whole schema (at ^ "." ^ key) kind (read key)
  in
  { at; form; args = List.map slot form.args }

and select ?listed schema (scope : Schema.scope) at value =
  let read = Json.record at [ "form"; "args" ] value in
  let id = Json.string at (read "form") in
  match List.find_opt (fun form -> Schema.form_id scope form = id) scope.forms with
  | None -> Source.fail "%s has unknown form %S in scope %s" at id scope.id
  | Some form -> occurrence ?listed schema (at ^ "." ^ id) form (read "args")

and items schema (scope : Schema.scope) at values =
  let seen = Hashtbl.create (List.length scope.forms) in
  let item i value =
    let path = Printf.sprintf "%s[%d]" at i in
    let entry = select schema scope path value in
    let id = Schema.form_id scope entry.form in
    if entry.form.cardinality = Optional && Hashtbl.mem seen id
    then Source.fail "%s repeats %s" path id;
    Hashtbl.replace seen id ();
    entry
  in
  { schema; scope; items = Json.list at values |> List.mapi item }
;;

let decode schema value =
  Source.protect (fun () ->
    let read = Json.record "values" [ "scope"; "items" ] value in
    let scope = Schema.scope schema (Json.string "scope" (read "scope")) in
    items schema scope "items" (read "items"))
;;

let iter visit document =
  let rec occurrence entry =
    visit entry;
    List.iter
      (fun (_, value) ->
         match value with
         | Block nested -> List.iter occurrence nested.items
         | Variant child -> occurrence child
         | Series { entries; _ } ->
           List.iter
             (function
               | Entry child -> occurrence child
               | Native _ -> ())
             entries
         | _ -> ())
      entry.args
  in
  List.iter occurrence document.items
;;
