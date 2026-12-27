open Polyglot

let path = "doc/arm/reference.rst"
let directive = ".. namedconf:statement:: "
let short = ":short:"

let suffix prefix s =
  let n = String.length prefix in
  String.trim (String.sub s n (String.length s - n))
;;

let index source =
  let rec fields indent = function
    | (line, s) :: rest when String.starts_with ~prefix:indent s && String.trim s <> "" ->
      let field = String.trim s in
      if String.starts_with ~prefix:short field
      then (line, suffix short field) :: fields indent rest
      else fields indent rest
    | _ -> []
  in
  let rec scan found = function
    | [] -> found
    | (line, s) :: rest when String.starts_with ~prefix:directive (String.trim s) ->
      let indent = String.make (String.index s '.' + 1) ' ' in
      scan ((suffix directive (String.trim s), (line, fields indent rest)) :: found) rest
    | _ :: rest -> scan found rest
  in
  String.split_on_char '\n' source |> List.mapi (fun i line -> i + 1, line) |> scan []
;;

let find ~version entries name =
  match
    List.filter_map (fun (key, entry) -> if name = key then Some entry else None) entries
  with
  | [ (line, [ (last, text) ]) ] when text <> "" ->
    let origin = Schema.origin ~last path line in
    let anchor =
      Printf.sprintf
        "https://bind9.readthedocs.io/en/v%s/reference.html#namedconf-statement-%s"
        version
        name
    in
    Some { Schema.text; origin; anchor; relation = Direct }
  | [] | [ (_, []) ] -> None
  | [ (line, _) ] ->
    Source.fail "%s:%d: expected one short description for %s" path line name
  | (line, _) :: _ -> Source.fail "%s:%d: ambiguous statement %s" path line name
;;
