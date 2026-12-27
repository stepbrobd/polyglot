open Polyglot
open Document

let calls at lookup (body : Program.t) =
  let rec expression : Program.expression -> unit = function
    | Call (name, args) ->
      if List.mem name body.parameters || List.mem name body.locals
      then Source.fail "%s calls local variable %s" at name;
      let fn = lookup at name in
      (match fn.form.name, List.assoc_opt "exec" fn.args with
       | "function", Some (Commands { body; _ }) ->
         if List.compare_lengths body.parameters args <> 0
         then Source.fail "%s calls %s with the wrong number of arguments" at name
       | _ -> Source.fail "%s requires a function named %s" at name);
      List.iter expression args
    | Binary (_, left, right) ->
      expression left;
      expression right
    | Number _ | Read _ -> ()
  in
  List.iter
    (function
      | Program.Assign (_, expr) | Return_value expr -> expression expr
      | Exit _ -> ())
    body.commands
;;

(* a fragment may refer to a definition supplied by its enclosing file *)
let check doc =
  let names = Hashtbl.create 16 in
  let device = ref false in
  let addresses = Hashtbl.create 16 in
  let lookup at name =
    match Hashtbl.find_opt names name with
    | Some item -> item
    | None -> Source.fail "%s requires a prior declaration of %s" at name
  in
  let rec check_argument item (slot, value) =
    let at = item.at ^ "." ^ slot in
    let rec check (kind : Schema.kind) =
      match value, kind with
      | _, Optional_arg { item; _ } -> check item
      | Identifier name, Symbol { targets; _ } ->
        let parent = lookup at name in
        if not (List.mem (Schema.form_id doc.scope parent.form) targets)
        then Source.fail "%s cannot reference %s of kind %s" at name parent.form.name
      | Reference { name; _ }, Integer_expr { ranges; _ } ->
        let binding = lookup at name in
        (match binding.form.name, List.assoc_opt "value" binding.args with
         | "define", Some (Integer n) ->
           if not (List.exists (fun (lo, hi) -> lo <= n && n <= hi) ranges)
           then Source.fail "%s constant %s is outside the permitted range" at name
         | _ -> Source.fail "%s requires an integer definition of %s" at name)
      | Reference { name; tag = "filter"; _ }, Named_choice _ ->
        if (lookup at name).form.name <> "filter"
        then Source.fail "%s requires a filter named %s" at name
      | Identifier name, Identifier _ when item.form.name = "table" ->
        if
          (not (List.mem name [ "master4"; "master6" ]))
          && not (String.starts_with ~prefix:"table-" (lookup at name).form.name)
        then Source.fail "%s requires a table named %s" at name
      | Block nested, _ -> List.iter check_arguments nested.items
      | Commands { body; _ }, _ -> calls at lookup body
      | _ -> ()
    in
    check (List.assoc slot item.form.args)
  and check_arguments item = List.iter (check_argument item) item.args in
  let check_copy item =
    let inherited =
      match List.assoc_opt "from" item.args with
      | Some (Identifier name) -> Hashtbl.mem addresses name
      | _ -> false
    in
    let address (field : occurrence) =
      match field.form.name, List.assoc_opt "address" field.args with
      | "neighbor", Some (Token ip) -> Some ip
      | _ -> None
    in
    let assigned =
      match List.assoc_opt "body" item.args with
      | Some (Block body) -> List.find_map address body.items
      | _ -> None
    in
    if inherited && Option.is_some assigned
    then Source.fail "%s repeats an inherited neighbor address" item.at;
    (* IPv4 uses mapped IPv6 addresses, so even 0.0.0.0 is nonzero *)
    let nonzero ip =
      not
        (String.contains ip ':'
         && String.for_all
              (function
                | '0' | '.' | ':' -> true
                | _ -> false)
              ip)
    in
    match List.assoc_opt "name" item.args with
    | Some (Identifier name)
      when inherited || Option.fold ~none:false ~some:nonzero assigned ->
      Hashtbl.add addresses name ()
    | _ -> ()
  in
  let declaration item =
    if String.ends_with ~suffix:"-device" item.form.name
    then (
      if !device then Source.fail "%s repeats a device declaration" item.at;
      device := true);
    let bind () =
      Option.iter
        (fun key ->
           match List.assoc key item.args with
           | Identifier name ->
             if Hashtbl.mem names name
             then Source.fail "%s repeats BIRD name %s" item.at name;
             Hashtbl.add names name item
           | _ -> Source.fail "%s expected an identifier for %s" item.at key)
        item.form.identity
    in
    (* the function is in scope within its own body, a parent must already exist *)
    let recursive = item.form.name = "function" in
    if recursive then bind ();
    check_arguments item;
    if String.ends_with ~suffix:"-bgp" item.form.name then check_copy item;
    if not recursive then bind ()
  in
  Source.protect (fun () -> if doc.scope.id = "root" then List.iter declaration doc.items)
;;
