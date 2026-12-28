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

(* native text stays inside its position when its strings and comments are complete and
   its braces balance. A separator outside braces could end the enclosing declaration *)
let enclosed ~skip ~stop =
  let skipped = compile skip in
  let pieces =
    Re.compile (Re.longest (Re.alt [ parse skip; parse stop; Re.set "{};" ]))
  in
  fun ~separated text ->
    let step depth piece =
      match depth, piece with
      | None, _ | _, `Text _ -> depth
      | Some n, `Delim groups ->
        (match Re.Group.get groups 0 with
         | "{" -> Some (n + 1)
         | "}" when n > 0 -> Some (n - 1)
         | ";" when n > 0 || separated -> depth
         | piece when skipped piece -> depth
         | _ -> None)
    in
    String.trim text <> ""
    && List.fold_left step (Some 0) (Re.split_full pieces text) = Some 0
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
