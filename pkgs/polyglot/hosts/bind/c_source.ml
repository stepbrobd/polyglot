open Polyglot

type t =
  { path : string
  ; digest : string
  ; lines : string array
  }

let read source path =
  let lines = Source.read source path |> String.split_on_char '\n' |> Array.of_list in
  { path; digest = List.assoc path (Source.files source); lines }
;;

(* BIND places the return type on the line before the function name *)
let section path lines ?(last = String.equal "}") name =
  let prefix = name ^ "(" in
  let invalid () = Source.fail "%s: expected one complete definition of %s" path name in
  let rec stop i =
    if i >= Array.length lines
    then invalid ()
    else if last lines.(i)
    then i
    else stop (i + 1)
  in
  let starts =
    Array.to_list lines
    |> List.filter_mapi (fun i s -> if String.starts_with ~prefix s then Some i else None)
  in
  match starts with
  | [ i ] when i > 0 ->
    let finish = stop i in
    let body = Array.sub lines (i - 1) (finish - i + 2) |> Array.to_list in
    Schema.origin path i ~last:(finish + 1), body
  | _ -> invalid ()
;;

let origin file ?last name = fst (section file.path file.lines ?last name)
