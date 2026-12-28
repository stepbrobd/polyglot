type program =
  { spec : Schema.program
  ; body : Program.t
  }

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
  | Identifier of string
  | Reference of
      { tag : string
      ; prefix : string
      ; name : string
      }
  | Block of t
  | Variant of occurrence
  | Series of
      { entries : occurrence list
      ; separator : string
      ; terminator : string
      }
  | Parameters of program
  | Locals of program
  | Commands of program
  | Omitted

let token at expected valid value =
  let s = Json.string at value in
  if not (valid s) then Json.mismatch at expected value;
  s
;;

let identifier schema at =
  token at "an identifier" (fun s -> Option.is_some (Schema.spell schema s))
;;

let integer at ranges value =
  let n = Json.int64 at value in
  if not (List.exists (fun (lo, hi) -> lo <= n && n <= hi) ranges)
  then (
    let interval (lo, hi) = Printf.sprintf "[%Ld,%Ld]" lo hi in
    Json.mismatch at (String.concat " or " (List.map interval ranges)) value);
  Integer n
;;

let reference schema at ~tag ~prefix value =
  let get = Json.record at [ tag ] value in
  let name = identifier schema (at ^ "." ^ tag) (get tag) in
  Reference { tag; prefix; name }
;;

let rec argument schema program at (kind : Schema.kind) value =
  match kind with
  | Optional_arg { item; _ } -> argument schema program at item value
  | Or_token { item; tokens } ->
    (match value with
     | `String s when List.mem s tokens -> Token s
     | _ -> argument schema program at item value)
  | Boolean { yes; no } -> Boolean { value = Json.bool at value; yes; no }
  | Integer ranges -> integer at ranges value
  | Integer_expr ranges ->
    (match value with
     | `Assoc _ -> reference schema at ~tag:"symbol" ~prefix:"" value
     | _ -> integer at ranges value)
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
  | Braced ->
    Token ("{" ^ token at "text with balanced braces" Lexical.balanced value ^ "}")
  | Word -> Token (token at "an unquoted word" Schema.word value)
  | Identifier | Symbol _ -> Identifier (identifier schema at value)
  | Named_choice { tokens; tag; prefix } ->
    (match value with
     | `String _ -> argument schema program at (Enum tokens) value
     | _ -> reference schema at ~tag ~prefix value)
  | Parameters -> Parameters (Lazy.force program)
  | Locals -> Locals (Lazy.force program)
  | Commands _ -> Commands (Lazy.force program)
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
  | Syntax start -> Token (Schema.render_syntax schema ~at ~start value)
  | Variant scope -> Variant (select schema (Schema.scope schema scope) at value)
  | Series { scope; separator; terminator } ->
    let scope = Schema.scope schema scope in
    let read i = select schema scope (Printf.sprintf "%s[%d]" at i) in
    Series { entries = List.mapi read (Json.list at value); separator; terminator }
  | Block name -> Block (items schema (Schema.scope schema name) at value)

and occurrence schema at (form : Schema.form) args =
  let optional = function
    | key, Schema.Optional_arg _ -> Some (key, `Null)
    | _ -> None
  in
  let defaults = List.filter_map optional form.args @ Program.defaults form.args in
  let read = Json.record ~defaults at (List.map fst form.args) args in
  (* parameters, locals and commands share one flow check *)
  let program =
    lazy
      (match (Schema.data schema).program with
       | None -> Source.fail "%s needs a program specification" at
       | Some spec -> { spec; body = Program.parse schema spec at form.args read })
  in
  let slot (key, kind) =
    match args with
    | `Assoc fields when not (List.mem_assoc key fields) -> key, Omitted
    | _ -> key, argument schema program (at ^ "." ^ key) kind (read key)
  in
  { at; form; args = List.map slot form.args }

and select schema (scope : Schema.scope) at value =
  let read = Json.record at [ "form"; "args" ] value in
  let id = Json.string at (read "form") in
  match List.find_opt (fun form -> Schema.form_id scope form = id) scope.forms with
  | None -> Source.fail "%s has unknown form %S in scope %s" at id scope.id
  | Some form -> occurrence schema (at ^ "." ^ id) form (read "args")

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

let rec iter_programs visit document =
  let occurrence { at; args; _ } =
    let field = function
      | _, Block nested -> iter_programs visit nested
      | _, Commands { spec; body } ->
        let name = function
          | key, Identifier s -> Some (key, `String s)
          | _ -> None
        in
        visit at (List.filter_map name args) spec body
      | _ -> ()
    in
    List.iter field args
  in
  List.iter occurrence document.items
;;
