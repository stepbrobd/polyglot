open Polyglot

let path = "doc/arm/reference.rst"
let directive = ".. namedconf:statement:: "
let short = ":short:"

let suffix prefix s =
  let n = String.length prefix in
  String.trim (String.sub s n (String.length s - n))
;;

let index source =
  let rec continuation indent last parts = function
    | (n, line) :: rest
      when String.starts_with ~prefix:indent line && String.trim line <> "" ->
      continuation indent n (String.trim line :: parts) rest
    | rest -> (last, String.concat " " (List.rev parts)), rest
  in
  let rec fields indent = function
    | (line, s) :: rest when String.starts_with ~prefix:indent s && String.trim s <> "" ->
      let field = String.trim s in
      if String.starts_with ~prefix:short field
      then (
        let deeper = String.make (String.index s ':' + 1) ' ' in
        let text, tail = continuation deeper line [ suffix short field ] rest in
        text :: fields indent tail)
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

let summary =
  let role = Re.Perl.compile_pat {|:([a-z]+):`([^`]+)`|} in
  let replace m =
    let value = Re.Group.get m 2 in
    if Re.Group.get m 1 = "rfc" then "RFC " ^ value else "`" ^ value ^ "`"
  in
  fun text -> Re.replace role ~f:replace text
;;

let find ?(path = path) ~version entries name =
  match
    List.filter_map (fun (key, entry) -> if name = key then Some entry else None) entries
  with
  | [ (line, [ (last, text) ]) ] when text <> "" ->
    let origin = Schema.origin ~last path line in
    let anchor =
      if String.ends_with ~suffix:".inc.rst" path
      then
        Printf.sprintf
          "https://github.com/isc-projects/bind9/blob/v%s/%s#L%d"
          version
          path
          line
      else
        Printf.sprintf
          "https://bind9.readthedocs.io/en/v%s/reference.html#namedconf-statement-%s"
          version
          name
    in
    Some { Schema.text = summary text; origin; anchor; relation = Direct }
  | [] | [ (_, []) ] -> None
  | [ (line, _) ] ->
    Source.fail "%s:%d: expected one short description for %s" path line name
  | (line, _) :: _ -> Source.fail "%s:%d: ambiguous statement %s" path line name
;;

let read ~version source =
  let dlz = "doc/arm/dlz.inc.rst" in
  let reference = index (Source.read source path) in
  let extension = index (Source.read source dlz) in
  function
  | ("dlz" | "search") as name -> find ~version ~path:dlz extension name
  | name -> find ~version reference name
;;

let lookup docs scope name =
  let parent key =
    Option.map (fun d -> { d with Schema.relation = Enclosing }) (docs key)
  in
  match scope, name with
  | scope, "dlz" when String.starts_with ~prefix:"zone." scope -> None
  | ("named.dlz" | "view.dlz"), "database" -> parent "dlz"
  | "named.key-store", "directory" -> parent "key-store"
  | _ -> docs name
;;
