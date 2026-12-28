(* Patterns come from the compiler. Both printers use the common POSIX subset. *)
let compile pattern =
  try
    let re = Re.compile (Re.whole_string (Re.no_group (Re.Posix.re pattern))) in
    if Re.execp re "" then Source.fail "empty lexeme admitted by %S" pattern;
    fun s -> Re.execp re s
  with
  | Re.Posix.Parse_error | Re.Posix.Not_supported ->
    Source.fail "invalid lexeme pattern %S" pattern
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
