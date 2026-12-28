open Polyglot
open Schema
module Fields = Map.Make (String)

type field =
  { path : string list
  ; inline : string option
  ; sequence : string option
  ; delegated : string list option
  ; notice : string option
  ; paths : string list list
  ; service_paths : string list list
  }

type resolver = Bgp

type t =
  { fields : field Fields.t
  ; resolver : resolver option
  }

let resolver plan = plan.resolver
let find plan id = Fields.find id plan.fields

module Binding = Polyglot_nixos.Binding

let presentation = function
  | "bird" -> Presentations.Bird.Layout.layout
  | "bind" -> Presentations.Bind.Layout.layout
  | _ -> Presentation.default
;;

let service_owner schema id =
  match Binding.select schema with
  | Ok _ -> Binding.delegated (data schema).language id
  | Error _ -> None
;;

let local ~service language scope (form : form) =
  let id = form_id scope form in
  let layout = presentation language in
  let path = layout.path scope form in
  let key = form.identity in
  let inline =
    let payload = List.filter (fun (name, _) -> Some name <> key) form.args in
    match payload with
    | [ ("value", Optional_arg _) ] -> None
    | [ ("value", _) ] -> Some "value"
    | _
      when match List.assoc_opt "body" payload with
           | Some (Block _) -> true
           | _ -> false -> Some "body"
    | _ -> None
  in
  let delegated = if service then Binding.delegated language id else None in
  let notice = layout.notice id in
  let sequence = layout.sequence scope form in
  { path; inline; sequence; delegated; notice; paths = []; service_paths = [] }
;;

let rec prefix xs ys =
  match xs, ys with
  | [], _ -> true
  | x :: xs, y :: ys when x = y -> prefix xs ys
  | _ -> false
;;

let check_paths entries =
  let rec check = function
    | (p, id) :: ((q, other) :: _ as rest) ->
      if prefix p q then Source.fail "Nix option collision between %s and %s" id other;
      check rest
    | _ -> ()
  in
  check (List.sort compare entries)
;;

(* Nix coerces these keys on both the ordered document and the constructor catalog *)
let document_key role name =
  if List.mem name [ "outPath"; "__toString" ]
  then Source.fail "reserved Nix %s %S" role name
;;

let option_key key =
  if key = "" then Source.fail "empty Nix option name";
  if List.mem key [ "_type"; "_module" ] then Source.fail "reserved Nix option %S" key
;;

(* keep the record when a singleton value could collide with a bare keyword *)
let token_choices scopes =
  let rec choice = function
    | Optional_arg { item; _ } -> choice item
    | Or_token { item = Variant id; _ } -> Some id
    | _ -> None
  in
  List.concat_map
    (fun s ->
       List.concat_map
         (fun (f : form) -> List.filter_map (fun (_, k) -> choice k) f.args)
         s.forms)
    scopes
;;

let make ?resolver schema =
  let t = data schema in
  let service =
    match Binding.select schema with
    | Ok binding -> Some binding.path
    | Error _ -> None
  in
  let public_fields plan s =
    let local (f : form) =
      let id = form_id s f in
      let field = Fields.find id plan in
      [ field.path, id ]
      @
      match field.sequence with
      | None -> []
      | Some key -> [ [ key ], s.id ^ "." ^ key ^ " sequence" ]
    in
    let keys = List.concat_map local s.forms |> List.sort_uniq compare in
    match Presentation.order (presentation t.language) s with
    | None -> keys
    | Some name -> ([ name ], s.id ^ " order") :: keys
  in
  let mixed = token_choices t.scopes in
  let add_scope plan s =
    let add plan (f : form) =
      let field = local ~service:(Option.is_some service) t.language s f in
      let field =
        if List.mem s.id mixed && List.length s.forms = 1
        then { field with inline = None }
        else field
      in
      List.iter option_key field.path;
      List.iter
        (fun (k, _) ->
           option_key k;
           document_key "argument" k)
        f.args;
      Fields.add (form_id s f) field plan
    in
    let plan = List.fold_left add plan s.forms in
    let write (f : form) =
      let id = form_id s f in
      let field = Fields.find id plan in
      Option.map (fun key -> [ key; String.concat "-" field.path ], id) field.sequence
    in
    check_paths (List.filter_map write s.forms);
    check_paths (public_fields plan s);
    plan
  in
  (* Follow actual occurrences of blocks. A reusable scope can have several
     public paths or no path from the selected root. *)
  let rec walk ?owner ancestors plan parent exposed s =
    let ancestors = s.id :: ancestors in
    let visit plan (f : form) =
      let id = form_id s f in
      let field = Fields.find id plan in
      let path = Option.value owner ~default:(parent @ field.path) in
      let exposed = exposed && Option.is_none field.delegated in
      let public =
        match field.sequence with
        | None -> [ path ]
        | Some name -> [ path; parent @ [ name; "*"; String.concat "-" field.path ] ]
      in
      let service_paths =
        match service with
        | Some base when exposed ->
          List.map (fun path -> base @ path) public @ field.service_paths
        | _ -> field.service_paths
      in
      let plan =
        Fields.add id { field with paths = public @ field.paths; service_paths } plan
      in
      let rec child path payload plan = function
        | arg, (Optional_arg { item; _ } | Or_token { item; _ }) ->
          child path payload plan (arg, item)
        | arg, Block id ->
          let nested = scope schema id in
          let prefix =
            if Some arg <> field.inline
            then payload @ [ arg ]
            else (
              let headers =
                List.filter_map
                  (fun (key, _) ->
                     if Some key = f.identity || key = arg
                     then None
                     else Some ([ key ], f.name ^ "." ^ key))
                  f.args
              in
              check_paths (headers @ public_fields plan nested);
              payload)
          in
          walk ancestors plan prefix exposed nested
        | arg, ((Variant id | Series { scope = id; _ }) as kind) ->
          if List.mem id ancestors
          then plan
          else (
            let prefix = if Some arg = field.inline then payload else payload @ [ arg ] in
            let nested = scope schema id in
            (* an untagged item is documented on the option that contains it *)
            let owner =
              match nested.forms with
              | [ _ ] -> Some (if Some arg = field.inline then path else prefix)
              | _ -> None
            in
            let prefix =
              match kind with
              | Series _ -> prefix @ [ "*" ]
              | _ -> prefix
            in
            List.iter
              (fun (variant : form) ->
                 let field = Fields.find (form_id nested variant) plan in
                 if field.path <> [ variant.name ] || Option.is_some field.delegated
                 then
                   Source.fail "invalid Nix variant path for %s" (form_id nested variant))
              nested.forms;
            walk ?owner ancestors plan prefix exposed nested)
        | _ -> plan
      in
      let descend path plan =
        (* each ordered write already names one payload within the sequence *)
        let payload =
          match owner, f.identity, f.cardinality with
          | Some _, _, _ -> parent
          | None, Some _, _ -> path @ [ "<name>" ]
          | None, None, Many when field.sequence = None -> path @ [ "*" ]
          | _ -> path
        in
        List.fold_left (child path payload) plan f.args
      in
      List.fold_right descend public plan
    in
    List.fold_left visit plan s.forms
  in
  Source.protect (fun () ->
    Option.iter
      (fun p -> List.iter (fun (op, _) -> document_key "operator" op) p.operators)
      t.program;
    Option.iter
      (fun g ->
         List.iter
           (fun (name, rules) ->
              document_key "nonterminal" name;
              List.iter (fun p -> document_key "production tag" p.tag) rules)
           g.rules)
      t.grammar;
    let fields = List.fold_left add_scope Fields.empty t.scopes in
    if Option.is_some resolver && (t.language <> "bird" || t.root <> "root")
    then Source.fail "unexpected BGP resolver";
    (presentation t.language).check schema;
    let fields = walk [] fields [] true (scope schema t.root) in
    { fields; resolver })
;;

let controls schema plan s =
  let t = data schema in
  let order =
    match Presentation.order (presentation t.language) s with
    | None -> []
    | Some key -> [ "order", `String key ]
  in
  match plan.resolver with
  | Some Bgp when s.id = t.root -> order @ [ "resolve", `String "bgp" ]
  | _ -> order
;;

let encode schema plan : Json.t =
  let optional key f value = Option.fold ~none:[] ~some:(fun v -> [ key, f v ]) value in
  let text v = `String v in
  let path xs = `List (List.map text xs) in
  let scope s =
    let field (form : form) =
      let f = find plan (form_id s form) in
      ( form.name
      , `Assoc
          ((if f.path = [ form.name ] then [] else [ "path", path f.path ])
           @ optional "inline" text f.inline
           @ optional "sequence" text f.sequence
           @ optional "delegated" path f.delegated
           @ optional "notice" text f.notice) )
    in
    s.id, `Assoc (("fields", `Assoc (List.map field s.forms)) :: controls schema plan s)
  in
  `Assoc (List.map scope (data schema).scopes)
;;
