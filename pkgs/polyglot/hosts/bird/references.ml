open Polyglot
open Document

(* A fragment may refer to a definition supplied by its enclosing file. *)
let check doc =
  let names = Hashtbl.create 16 in
  let rec check_argument item (slot, value) =
    match value, List.assoc slot item.form.args with
    | Reference { name; _ }, Schema.Integer_expr { ranges; _ } ->
      (match Hashtbl.find_opt names name with
       | Some (Some n) ->
         if not (List.exists (fun (lo, hi) -> lo <= n && n <= hi) ranges)
         then
           Source.fail
             "%s.%s constant %s is outside the permitted range"
             item.at
             slot
             name
       | _ ->
         Source.fail "%s.%s requires a prior integer definition of %s" item.at slot name)
    | Block nested, _ -> List.iter check_arguments nested.items
    | _ -> ()
  and check_arguments item = List.iter (check_argument item) item.args in
  let declaration item =
    check_arguments item;
    match item.form.identity with
    | None -> ()
    | Some key ->
      (match List.assoc key item.args with
       | Identifier name ->
         if Hashtbl.mem names name then Source.fail "%s repeats BIRD name %s" item.at name;
         let number =
           match item.form.name, List.assoc_opt "value" item.args with
           | "define", Some (Integer n) -> Some n
           | _ -> None
         in
         Hashtbl.add names name number
       | _ -> Source.fail "%s expected an identifier for %s" item.at key)
  in
  Source.protect (fun () -> if doc.scope.id = "root" then List.iter declaration doc.items)
;;
