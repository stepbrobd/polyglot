open Polyglot

type t =
  { path : string
  ; lines : string array
  }

let read source path =
  let lines =
    Source.read source path
    |> Polyglot_c.active ~keep_literals:true ~path
    |> String.split_on_char '\n'
    |> Array.of_list
  in
  { path; lines }
;;

(* BIND places the return type on the line before the function name *)
let section path lines ?(last = String.equal "}") name =
  let prefix = name ^ "(" in
  let invalid () = Source.fail "%s: expected one complete definition of %s" path name in
  let line i = if i < Array.length lines then lines.(i) else invalid () in
  let rec signature i =
    let s = line i in
    if String.ends_with ~suffix:") {" s
    then Some i
    else if String.ends_with ~suffix:");" s
    then None
    else if String.ends_with ~suffix:"," s
    then signature (i + 1)
    else invalid ()
  in
  (* a missing brace must not extend an origin into the next definition *)
  let rec body i =
    let s = line i in
    if s = "}"
    then i
    else if s = "" || String.ends_with ~suffix:":" s
    then body (i + 1)
    else (
      match s.[0] with
      | ' ' | '\t' | '#' | '/' -> body (i + 1)
      | _ -> invalid ())
  in
  let rec stop i = if last (line i) then i else stop (i + 1) in
  let starts =
    Array.to_list lines
    |> List.filter_mapi (fun i s ->
      if String.starts_with ~prefix s
      then Option.map (fun last -> i, last) (signature i)
      else None)
  in
  match starts with
  | [ (i, signature) ] when i > 0 ->
    let finish = stop (body (signature + 1)) in
    let body = Array.sub lines (i - 1) (finish - i + 2) |> Array.to_list in
    Schema.origin path i ~last:(finish + 1), body
  | _ -> invalid ()
;;

let origin file ?last name = fst (section file.path file.lines ?last name)

let require file name fragments =
  let origin, body = section file.path file.lines name in
  let body = String.concat "\n" body in
  let code = lazy (Polyglot_c.active ~path:file.path body) in
  List.iter
    (fun affix ->
       let text = if String.contains affix '"' then body else Lazy.force code in
       if not (String.includes ~affix text)
       then Source.fail "%s: expected %S in %s" file.path affix name)
    fragments;
  origin
;;

let block file name test =
  let origin, body = section file.path file.lines name in
  let fail () = Source.fail "%s: expected one block %s in %s" file.path test name in
  match
    List.filter_mapi (fun i s -> if String.trim s = test then Some (i, s) else None) body
  with
  | [ (i, line) ] ->
    let stop = String.sub line 0 (String.length line - String.length test) ^ "}" in
    let lines = List.drop i body in
    let n = Option.value ~default:(-1) (List.find_index (( = ) stop) lines) in
    if n < 1 then fail ();
    ( Schema.origin file.path (origin.line + i) ~last:(origin.line + i + n)
    , List.take (n + 1) lines )
  | _ -> fail ()
;;

(* the row of a clause in the tables that a scope lists in its set *)
let clause file scope name =
  let array name =
    let prefix = "static cfg_clausedef_t " ^ name ^ "[] = {" in
    let rec rows i =
      if i = Array.length file.lines
      then []
      else
        (i + 1, file.lines.(i))
        :: (if String.ends_with ~suffix:"};" file.lines.(i) then [] else rows (i + 1))
    in
    Array.find_index (String.starts_with ~prefix) file.lines
    |> Option.fold ~none:[] ~some:rows
  in
  let words s =
    String.split_on_char
      ' '
      (String.map
         (function
           | ',' | '\t' -> ' '
           | c -> c)
         s)
  in
  array ("*" ^ scope ^ "_clausesets")
  |> List.concat_map (fun (_, s) -> words s)
  |> List.filter (String.ends_with ~suffix:"_clauses")
  |> List.concat_map array
  |> List.find_map (fun (line, s) ->
    if String.includes ~affix:(Printf.sprintf "{ %S," name) s
    then Some (Schema.origin file.path line)
    else None)
;;
