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

let ipv4 s =
  let octet s =
    match int_of_string_opt s with
    | Some n -> n >= 0 && n <= 255 && string_of_int n = s
    | None -> false
  in
  let parts = String.split_on_char '.' s in
  List.length parts = 4 && List.for_all octet parts
;;

let ip s =
  if not (String.contains s ':')
  then ipv4 s
  else (
    let pos = String.rindex s ':' + 1 in
    let tail = String.sub s pos (String.length s - pos) in
    (* system parsers may accept an interface suffix that needs its own slot *)
    String.for_all (fun c -> Char.Ascii.is_hex_digit c || c = ':' || c = '.') s
    && ((not (String.contains tail '.')) || ipv4 tail)
    &&
    try
      ignore (Unix.inet_addr_of_string s);
      true
    with
    | Failure _ -> false)
;;

(* All host bits of a prefix must be zero. Split an IPv4 tail into two words. *)
let aligned address prefix =
  let octets s = String.split_on_char '.' s |> List.map int_of_string in
  let v6 () =
    let words = function
      | "" -> []
      | s when String.contains s '.' ->
        (match octets s with
         | [ a; b; c; d ] -> [ (a lsl 8) lor b; (c lsl 8) lor d ]
         | _ -> assert false)
      | s -> [ int_of_string ("0x" ^ s) ]
    in
    let fields = String.split_on_char ':' address in
    let n = Option.value ~default:8 (List.find_index (( = ) "") fields) in
    let left = List.concat_map words (List.take n fields) in
    let right = List.concat_map words (List.drop n fields) in
    left @ List.init (8 - List.length left - List.length right) (fun _ -> 0) @ right
  in
  let width, words =
    if String.contains address ':' then 16, v6 () else 8, octets address
  in
  let rec check bits = function
    | [] -> bits <= 0
    | value :: rest ->
      let host = Int.min width (Int.max 0 (width - bits)) in
      value land ((1 lsl host) - 1) = 0 && check (bits - width) rest
  in
  check prefix words
;;

let address ~family ~zone ~prefix s =
  let parts = String.split_on_char '/' s in
  let host = List.hd parts in
  let zones = String.split_on_char '%' host in
  let addr = List.hd zones in
  let v6 = String.contains addr ':' in
  (family = Schema.Both || family = if v6 then Schema.V6 else Schema.V4)
  && ip addr
  && (match zones with
      | [ _ ] -> true
      | [ _; id ] -> zone && v6 && Schema.word id
      | _ -> false)
  &&
  match parts with
  | [ _ ] -> true
  | [ _; length ] when prefix ->
    (match int_of_string_opt length with
     | Some n -> string_of_int n = length && n >= 0 && n <= 128 && aligned addr n
     | None -> false)
  | _ -> false
;;

let token at expected valid value =
  let s = Json.string at value in
  if not (valid s) then Json.mismatch at expected value;
  s
;;

let identifier at max_length =
  token
    at
    (Printf.sprintf "an identifier of at most %d characters" max_length)
    (Schema.identifier ~max_length)
;;

let integer at ranges value =
  let n = Json.int64 at value in
  if not (List.exists (fun (lo, hi) -> lo <= n && n <= hi) ranges)
  then (
    let interval (lo, hi) = Printf.sprintf "[%Ld,%Ld]" lo hi in
    Json.mismatch at (String.concat " or " (List.map interval ranges)) value);
  Integer n
;;

let reference at ~tag ~prefix max_length value =
  let get = Json.record at [ tag ] value in
  let name = identifier (at ^ "." ^ tag) max_length (get tag) in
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
  | Integer_expr { ranges; max_length } ->
    (match value with
     | `Assoc _ -> reference at ~tag:"symbol" ~prefix:"" max_length value
     | _ -> integer at ranges value)
  | Quoted { allow_backslash; nonempty } ->
    let valid s =
      ((not nonempty) || s <> "")
      && (allow_backslash || not (String.contains s '\\'))
      && not
           (String.exists
              (function
                | '"' | '\n' | '\r' -> true
                | _ -> false)
              s)
    in
    let expected =
      if allow_backslash
      then "single-line text without double quotes"
      else "single-line text without double quotes or backslashes"
    in
    let expected = if nonempty then "nonempty " ^ expected else expected in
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
  | Escaped -> Quoted (token at "escapable text" Lexical.escaped value |> Lexical.quote)
  | Braced ->
    Token ("{" ^ token at "text with balanced braces" Lexical.balanced value ^ "}")
  | Word -> Token (token at "an unquoted word" Schema.word value)
  | Identifier { max_length } | Symbol { max_length; _ } ->
    Identifier (identifier at max_length value)
  | Named_choice { tokens; tag; prefix; max_length } ->
    (match value with
     | `String _ -> argument schema program at (Enum tokens) value
     | _ -> reference at ~tag ~prefix max_length value)
  | Parameters -> Parameters (Lazy.force program)
  | Locals -> Locals (Lazy.force program)
  | Commands _ -> Commands (Lazy.force program)
  | Ip { family; prefix; zone } ->
    let expected =
      match family, prefix with
      | _, true -> "an IP address or network prefix"
      | V4, _ -> "an IPv4 address in dotted decimal"
      | V6, _ -> "an IPv6 address"
      | Both, _ -> "an IPv4 or IPv6 address"
    in
    Token (token at expected (address ~family ~prefix ~zone) value)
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
       | Some spec -> { spec; body = Program.parse spec at form.args read })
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
