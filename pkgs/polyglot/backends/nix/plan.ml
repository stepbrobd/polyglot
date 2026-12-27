open Polyglot
open Schema
module Fields = Map.Make (String)

type field =
  { path : string list
  ; key : string option
  ; inline : string option
  ; sequence : string option
  ; delegated : string list option
  ; notice : string option
  ; paths : string list list
  ; service_paths : string list list
  }

type t = field Fields.t

let find plan id = Fields.find id plan

let local language scope (form : form) =
  let id = form_id scope form in
  let path =
    match language, id with
    | "bird", _
      when scope.id = "root"
           && List.exists
                (fun prefix -> String.starts_with ~prefix form.name)
                [ "protocol-"; "template-"; "anonymous-" ] ->
      String.split_on_char '-' form.name
    | "bird", _ when scope.id = "root" && String.starts_with ~prefix:"table-" form.name ->
      [ "table"; String.sub form.name 6 (String.length form.name - 6) ]
    | "bird", ("bgp.local-as" | "bgp.local-address" | "bgp.local-port") ->
      String.split_on_char '-' form.name
    | _ -> [ form.name ]
  in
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
  let delegated =
    match language, id with
    | "bind", "options.forward" -> Some [ "services"; "bind"; "forward" ]
    | _ -> None
  in
  let notice =
    match language, id with
    | "bird", "bgp.password" ->
      Some
        "Use public test values only. BIRD settings enter the Nix store and can appear \
         in build logs."
    | _ -> None
  in
  let sequence =
    match language, scope.id, form.cardinality, form.assigns with
    | "bird", "bgp", Many, Some _ -> Some "updates"
    | _ -> None
  in
  { path; key; inline; sequence; delegated; notice; paths = []; service_paths = [] }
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

(* Validate the slot contracts used by the BIRD scheduler. *)
let check_scheduler schema =
  let require scope_id name =
    let forms = (scope schema scope_id).forms in
    match List.find_opt (fun (f : form) -> f.name = name) forms with
    | Some f -> f
    | None -> Source.fail "missing BIRD scheduler input %s.%s" scope_id name
  in
  let declaration name =
    let f = require "root" name in
    if f.identity <> Some "name" then Source.fail "expected a named BIRD %s" name;
    f
  in
  let slot (f : form) name expected =
    if List.assoc_opt name f.args <> Some expected
    then Source.fail "unexpected BIRD scheduler slot %s.%s" f.name name
  in
  ignore (declaration "protocol-device");
  let targets = [ "root.template-bgp"; "root.protocol-bgp" ] in
  List.iter
    (fun name ->
       let f =
         if String.starts_with ~prefix:"anonymous-" name
         then require "root" name
         else declaration name
       in
       slot f "body" (Block "bgp");
       match List.assoc_opt "from" f.args with
       | Some (Optional_arg { item = Symbol { targets = actual; _ }; _ })
         when actual = targets -> ()
       | _ -> Source.fail "expected a BGP parent in root.%s" name)
    [ "template-bgp"; "protocol-bgp"; "anonymous-template-bgp"; "anonymous-protocol-bgp" ];
  let symbolic (_, kind) =
    match kind with
    | Integer_expr _ | Optional_arg { item = Integer_expr _; _ } -> true
    | _ -> false
  in
  let uses_constant (f : form) = List.exists symbolic f.args in
  List.iter
    (fun scope ->
       List.iter
         (fun (f : form) ->
            if uses_constant f
            then (
              match scope.id, f.identity, f.cardinality with
              | "bgp", None, Optional -> ()
              | "bgp", None, Many when Option.is_some f.assigns -> ()
              | _ ->
                Source.fail "unsupported BIRD integer reference in %s" (form_id scope f)))
         scope.forms)
    (data schema).scopes;
  let root = (scope schema "root").forms in
  if
    List.exists uses_constant (scope schema "bgp").forms
    || List.exists (fun (f : form) -> f.name = "define") root
  then (
    let define = declaration "define" in
    (match List.remove_assoc "name" define.args with
     | [ ("value", Integer _) ] -> ()
     | _ -> Source.fail "expected an integer BIRD definition");
    let before_peer = List.take_while (fun (f : form) -> f.name <> "template-bgp") root in
    if not (List.mem define before_peer)
    then Source.fail "BIRD definitions must precede BGP declarations");
  let channel =
    match (require "bgp" "ipv4").args with
    | [ ("value", Block id) ] -> id
    | _ -> Source.fail "expected a BIRD channel scope"
  in
  List.iter
    (fun (f : form) ->
       match f.args with
       | [ ("value", Block _) ] -> slot f "value" (Block channel)
       | _ -> ())
    (scope schema "bgp").forms;
  let fn = declaration "function" in
  slot fn "args" Parameters;
  slot fn "vars" Locals;
  slot fn "exec" (Commands Return);
  let filter = declaration "filter" in
  slot filter "vars" Locals;
  slot filter "exec" (Commands Decision);
  List.iter
    (fun name ->
       match (require channel name).args with
       | [ ("value", Named_choice { tag = "filter"; prefix = "filter "; _ }) ] -> ()
       | _ -> Source.fail "expected a filter reference in %s.%s" channel name)
    [ "import"; "export" ]
;;

let make schema =
  let t = data schema in
  let service =
    match Polyglot_nixos.Binding.select schema with
    | Ok _ -> Some [ "services"; t.language; "settings" ]
    | Error _ -> None
  in
  let add_scope plan s =
    let add (plan, paths) f =
      let id = form_id s f in
      let field = local t.language s f in
      let paths =
        match field.sequence with
        | None -> paths
        | Some name -> ([ name; "*"; f.name ], id) :: paths
      in
      Fields.add id field plan, (field.path, id) :: paths
    in
    let plan, paths = List.fold_left add (plan, []) s.forms in
    check_paths paths;
    plan
  in
  (* Follow actual occurrences of blocks. A reusable scope can have several
     public paths or no path from the selected root. *)
  let rec walk plan parent exposed s =
    let visit plan (f : form) =
      let id = form_id s f in
      let field = find plan id in
      let path = parent @ field.path in
      let exposed = exposed && Option.is_none field.delegated in
      let public =
        match field.sequence with
        | None -> [ path ]
        | Some name -> [ path; parent @ [ name; "*"; f.name ] ]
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
      let payload =
        match field.key, f.cardinality with
        | Some _, _ -> path @ [ "<name>" ]
        | None, Many -> path @ [ "*" ]
        | None, Optional -> path
      in
      let child plan = function
        | arg, Block id ->
          let nested = scope schema id in
          let prefix =
            if Some arg <> field.inline
            then payload @ [ arg ]
            else (
              let headers =
                List.filter_map
                  (fun (key, _) ->
                     if Some key = field.key || key = arg
                     then None
                     else Some ([ key ], f.name ^ "." ^ key))
                  f.args
              in
              let child (c : form) =
                let name = form_id nested c in
                (find plan name).path, name
              in
              check_paths (headers @ List.map child nested.forms);
              payload)
          in
          walk plan prefix exposed nested
        | _ -> plan
      in
      List.fold_left child plan f.args
    in
    List.fold_left visit plan s.forms
  in
  Source.protect (fun () ->
    let fields = List.fold_left add_scope Fields.empty t.scopes in
    if t.language = "bird" && t.root = "root" then check_scheduler schema;
    walk fields [] true (scope schema t.root))
;;

let encode plan : Json.t =
  let option f = function
    | None -> `Null
    | Some v -> f v
  in
  let text v = `String v in
  let path xs = `List (List.map text xs) in
  let field (id, f) =
    let optional name = function
      | Some value -> [ name, text value ]
      | None -> []
    in
    ( id
    , `Assoc
        (optional "notice" f.notice
         @ optional "sequence" f.sequence
         @ [ "path", path f.path
           ; "key", option text f.key
           ; "inline", option text f.inline
           ; "delegated", option path f.delegated
           ]) )
  in
  `Assoc (List.map field (Fields.bindings plan))
;;
