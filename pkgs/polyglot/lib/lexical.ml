(* Patterns come from the compiler. Both printers use the common POSIX subset. *)
let parse pattern =
  try
    (* Re.Posix excludes LF from negated classes even without REG_NEWLINE *)
    let posix = Re.Posix.re pattern in
    Re.no_group
      (if String.includes ~affix:"[^" pattern
       then Re.Perl.re ~opts:[ `Dotall; `Dollar_endonly ] pattern
       else posix)
  with
  | Re.Posix.Parse_error
  | Re.Posix.Not_supported
  | Re.Perl.Parse_error
  | Re.Perl.Not_supported -> Source.fail "invalid lexeme pattern %S" pattern
;;

let compile ?(witness = false) pattern =
  let expr = parse pattern in
  let re = Re.compile (Re.whole_string expr) in
  if Re.execp re "" then Source.fail "empty lexeme admitted by %S" pattern;
  let matches s = Re.execp re s in
  if witness
  then (
    (* Re.witness ignores assertions and can choose a zero byte for a class *)
    let candidate =
      try Re.witness expr with
      | Invalid_argument _ | Assert_failure _ -> Source.fail "cannot witness %S" pattern
    in
    let rec valid c =
      let word =
        String.map
          (function
            | '\000' -> Char.chr c
            | v -> v)
          candidate
      in
      (String.is_valid_utf_8 word && matches word)
      || (c < 127 && String.contains candidate '\000' && valid (c + 1))
    in
    if not (valid 1) then Source.fail "no checked token for pattern %S" pattern);
  matches
;;

let nesting token =
  let has = String.exists (String.contains token) in
  if has "([{" then 1 else if has ")]}" then -1 else 0
;;

type ending =
  | Blank
  | Unfinished
  | Block
  | Separator

(* Native text must not leave its position, so its strings, comments and brackets are
   complete. Outside brackets a comma, a separator or a block needs a rule that derives one.
   The latter two end the text, unless it is a [whole] statement in a list, where others can
   follow. A rule that [closes] always ends that way, and so must its text. *)
let enclosed ~string ~comment ~stop =
  let quoted = compile string
  and hidden = compile comment in
  let pieces =
    Re.compile
      (Re.longest (Re.alt [ parse string; parse comment; parse stop; Re.set "()[]{},;" ]))
  in
  fun ~derives ~closes ~whole text ->
    let step state piece =
      let token =
        match piece with
        | `Text s -> if String.trim s = "" then None else Some ""
        | `Delim groups ->
          let s = Re.Group.get groups 0 in
          if hidden s then None else Some s
      in
      match state, token with
      | None, _ | _, None -> state
      | Some (0, Separator), _ when not whole -> None
      | Some (0, Block), Some token when (not whole) && token <> ";" -> None
      | Some (depth, _), Some token ->
        (match token, nesting token with
         | "{", _ when depth = 0 && not (derives "{") -> None
         | ("," | ";"), _ when depth > 0 -> state
         | ";", _ when derives ";" -> Some (0, Separator)
         | ",", _ when derives "," -> Some (0, Unfinished)
         | ("," | ";"), _ -> None
         | "}", _ when depth = 1 -> Some (0, Block)
         | _ when token = "" || quoted token -> Some (depth, Unfinished)
         | _, 0 -> None
         | _, change ->
           if depth + change < 0 then None else Some (depth + change, Unfinished))
    in
    (* a string can follow, which would complete an open string or include *)
    match List.rev (Re.split_full pieces (text ^ "\"")) with
    | `Delim quote :: rest when Re.Group.get quote 0 = "\"" ->
      (match List.fold_left step (Some (0, Blank)) (List.rev rest) with
       | Some (0, (Block | Separator)) -> true
       | Some (0, Unfinished) -> not closes
       | _ -> false)
    | _ -> false
;;

(* Native lines hold complete statements. A brace that stands alone opens or closes a block,
   and a backslash joins two lines. A block cannot come first, where it could belong to the
   statement before the text *)
let lines ~string ~comment ~stop ~word =
  let hidden = compile comment in
  let stop = Re.compile (parse stop) in
  let joined = "\\\n" in
  let pieces =
    Re.compile (Re.alt [ parse string; parse comment; parse word; Re.str joined ])
  in
  let blank = String.for_all (fun c -> c = ' ' || c = '\t' || c = '\n') in
  let word = function
    | `Text s -> if blank s then Some "" else None
    | `Delim groups ->
      let s = Re.Group.get groups 0 in
      Some (if s = joined || hidden s then "" else s)
  in
  let nest depth word =
    match depth, word with
    | None, _ | _, None | Some 0, Some "}" -> None
    | Some n, Some "{" -> Some (n + 1)
    | Some n, Some "}" -> Some (n - 1)
    | _ -> depth
  in
  fun text ->
    let words = List.map word (Re.split_full pieces text) in
    let first = List.find_opt (( <> ) (Some "")) words in
    (not (Re.execp stop text))
    && Option.is_some first
    && (not (List.mem first [ Some (Some "{"); Some (Some "{}") ]))
    && List.fold_left nest (Some 0) words = Some 0
;;

(* The same for a language where [terminator] or a block ends a statement and a line break
   only separates words. A string ends its word, so another word cannot touch it *)
let statements ~string ~comment ~stop ~word ~terminator =
  let quoted = compile string
  and hidden = compile comment in
  let stop = Re.compile (parse stop) in
  let marks = Re.alt [ Re.str terminator; Re.set "{}" ] in
  let pieces = Re.compile (Re.alt [ parse string; parse comment; parse word; marks ]) in
  let blank = String.for_all (String.contains " \t\r\n") in
  let step state piece =
    match state, piece with
    | None, _ | _, `Text "" -> state
    | Some (depth, begun, _), `Text s ->
      if blank s then Some (depth, begun, false) else None
    | Some (depth, begun, closed), `Delim groups ->
      (match Re.Group.get groups 0 with
       | "{" -> if begun then Some (depth + 1, false, false) else None
       | "}" -> if begun || depth = 0 then None else Some (depth - 1, false, false)
       | s when s = terminator -> if begun then Some (depth, false, false) else None
       | _ when closed -> None
       | s when hidden s -> state
       | s -> Some (depth, true, quoted s))
  in
  fun text ->
    let words = Re.split_full pieces text in
    let statement = function
      | `Text _ -> false
      | `Delim groups -> not (hidden (Re.Group.get groups 0))
    in
    (not (Re.execp stop text))
    && List.exists statement words
    && List.fold_left step (Some (0, false, false)) words = Some (0, false, false)
;;

(* Backslashes are preserved except for the one immediately escaping a quote.
   An odd run before a quote or the closing delimiter cannot round trip. *)
let escaped s =
  let rec check i =
    if i = String.length s
    then true
    else if s.[i] <> '\\'
    then check (i + 1)
    else i + 1 < String.length s && s.[i + 1] <> '"' && check (i + 2)
  in
  check 0
;;

let quote s = String.split_on_char '"' s |> String.concat "\\\""

(* every backslash and quote is escaped *)
let escape s = String.split_on_char '\\' s |> String.concat "\\\\" |> quote

(* Braces in opaque plugin arguments nest even inside quotes and comments. *)
let balanced s =
  let rec check i depth =
    if i >= String.length s
    then i = String.length s && depth = 0
    else (
      match s.[i] with
      | '\\' -> check (i + 2) depth
      | '{' -> check (i + 1) (depth + 1)
      | '}' -> depth > 0 && check (i + 1) (depth - 1)
      | _ -> check (i + 1) depth)
  in
  check 0 0
;;

let word s =
  s <> ""
  && String.for_all
       (function
         | 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '_' | '-' | '.' -> true
         | _ -> false)
       s
;;

(* some system parsers accept extra leading zeroes in IPv6 groups *)
let address ~family ~zone ~prefix text =
  let exception Invalid in
  let require b = if not b then raise Invalid in
  let decimal s max =
    match int_of_string_opt s with
    | Some n when n >= 0 && n <= max && string_of_int n = s -> n
    | _ -> raise Invalid
  in
  let octets ?(compact = false) s =
    let fields = String.split_on_char '.' s in
    let missing = 4 - List.length fields in
    require (missing = 0 || (compact && missing > 0));
    List.map (fun field -> decimal field 255) fields @ List.init missing (fun _ -> 0)
  in
  let words s =
    let hex field =
      require
        (field <> ""
         && String.length field <= 4
         && String.for_all Char.Ascii.is_hex_digit field);
      int_of_string ("0x" ^ field)
    in
    let groups s = if s = "" then [] else List.map hex (String.split_on_char ':' s) in
    let mixed =
      match String.split_last ~sep:":" s with
      | Some (left, tail) when String.contains tail '.' ->
        (match octets tail with
         | [ a; b; c; d ] ->
           Printf.sprintf "%s:%x:%x" left ((a lsl 8) lor b) ((c lsl 8) lor d)
         | _ -> raise Invalid)
      | _ -> s
    in
    match String.split_first ~sep:"::" mixed with
    | None ->
      let xs = groups mixed in
      require (List.length xs = 8);
      xs
    | Some (l, r) ->
      let left = groups l
      and right = groups r in
      let missing = 8 - List.length left - List.length right in
      require (missing > 0);
      left @ List.init missing (fun _ -> 0) @ right
  in
  try
    let host, length =
      match String.split_first ~sep:"/" text with
      | None -> text, None
      | Some (host, n) ->
        require (Option.is_some prefix);
        host, Some (decimal n 128)
    in
    let v6 = String.contains host ':' in
    let address, scope =
      match String.split_first ~sep:"%" host with
      | None -> host, None
      | Some (s, id) ->
        require (zone && v6 && word id && String.length host <= 127);
        s, Some id
    in
    require
      (family = Schema_types.Both
       || family = if v6 then Schema_types.V6 else Schema_types.V4);
    let width, values =
      if v6
      then 16, words address
      else (
        let compact = prefix = Some Schema_types.Compact && Option.is_some length in
        8, octets ~compact address)
    in
    (* numeric scopes must consume the entire token. Only link-local addresses
       can use an interface name, which the host resolves at parse time. *)
    Option.iter
      (fun id ->
         match id.[0] with
         | '0' .. '9' -> ignore (decimal id 4294967295)
         | '-' -> raise Invalid
         | _ -> require (List.hd values land 0xffc0 = 0xfe80))
      scope;
    (* all host bits of a prefix must be zero *)
    let rec aligned bits = function
      | [] -> bits <= 0
      | n :: rest ->
        let host = Int.min width (Int.max 0 (width - bits)) in
        n land ((1 lsl host) - 1) = 0 && aligned (bits - width) rest
    in
    Option.fold ~none:true ~some:(fun bits -> aligned bits values) length
  with
  | Invalid -> false
;;
