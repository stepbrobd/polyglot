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

let delegated language id =
  let bind name = Some [ "services"; "bind"; name ] in
  match language, id with
  | "bind", "options.listen-on" -> bind "listenOn"
  | "bind", "options.listen-on-v6" -> bind "listenOnIpv6"
  | "bind", "options.allow-query-cache" -> bind "cacheNetworks"
  | "bind", "options.blackhole" -> bind "blockedNetworks"
  | "bind", "options.forward" -> bind "forward"
  | "bind", "options.forwarders" -> bind "forwarders"
  | "bind", "options.directory" -> bind "directory"
  | "bind", ("options.pid-file" | "named.controls") -> bind "configFile"
  | _ -> None
;;

let service_owner schema id =
  match Polyglot_nixos.Binding.select schema with
  | Ok _ -> delegated (data schema).language id
  | Error _ -> None
;;

let local ~service language scope (form : form) =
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
    | "bird", _
      when List.mem scope.id [ "static"; "bgp.channel" ]
           && String.starts_with ~prefix:"igp-table-" form.name ->
      [ "igp-table"; String.sub form.name 10 (String.length form.name - 10) ]
    | "bird", ("bgp.local-as" | "bgp.local-address" | "bgp.local-port") ->
      String.split_on_char '-' form.name
    | "bind", _
      when List.mem scope.id [ "named"; "view" ]
           && (form.identity = Some "name" || form.name = "zone-block")
           && String.starts_with ~prefix:"zone-" form.name ->
      [ "zone"; String.sub form.name 5 (String.length form.name - 5) ]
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
  let delegated = if service then delegated language id else None in
  let notice =
    match language, id with
    | ( "bind"
      , ( "named.dlz.database"
        | "view.dlz.database"
        | "named.key-store.pkcs11-uri"
        | "named.key.secret"
        | "view.key.secret"
        | "options.cookie-secret" ) ) ->
      Some
        "Keep credentials out of BIND settings. Nix stores the configuration and may \
         print it in build logs."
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
  let root = (scope schema "root").forms in
  let body (f : form) =
    match List.assoc_opt "body" f.args with
    | Some (Block id) -> Some id
    | _ -> None
  in
  let protocols = List.filter_map body root |> List.sort_uniq String.compare in
  let bgp = List.exists (fun scope -> scope.id = "bgp") (data schema).scopes in
  let bgp_channels = [ "bgp.channel"; "bgp.flow" ] in
  let channels = "channel" :: (if bgp then bgp_channels else []) in
  let blocks = ("table" :: "table.prefix" :: channels) @ protocols in
  let tables =
    List.filter_map
      (fun (f : form) ->
         if String.starts_with ~prefix:"table-" f.name
         then Some ("root." ^ f.name)
         else None)
      root
  in
  let validate id =
    let scope =
      match body (declaration ("protocol-" ^ id)) with
      | Some scope
        when id = scope
             || ((not (List.mem id [ "bgp"; "device" ]))
                 && (not (List.mem scope [ "bgp"; "device" ]))
                 && String.starts_with ~prefix:scope id) -> scope
      | _ -> Source.fail "unexpected BIRD protocol body for %s" id
    in
    let peers = [ "template-" ^ id; "protocol-" ^ id ] in
    let targets = List.map (( ^ ) "root.") peers in
    let header (f : form) =
      let anonymous = String.starts_with ~prefix:"anonymous-" f.name in
      let expected = if id = "device" then Optional else Many in
      if f.cardinality <> expected || anonymous <> Option.is_none f.identity
      then Source.fail "unexpected protocol declaration shape in root.%s" f.name;
      slot f "body" (Block scope);
      match List.assoc_opt "from" f.args with
      | None when id <> "bgp" -> ()
      | Some (Optional_arg { item = Symbol actual; _ }) when actual = targets -> ()
      | _ -> Source.fail "unsupported protocol parent in root.%s" f.name
    in
    List.iter (fun name -> header (declaration name)) peers;
    if id = "device" || id = "bgp"
    then List.iter (fun name -> header (require "root" ("anonymous-" ^ name))) peers
  in
  let protocol (f : form) =
    match String.split_on_char '-' f.name with
    | [ ("protocol" | "template"); id ] | [ "anonymous"; ("protocol" | "template"); id ]
      -> Some id
    | _ -> None
  in
  (if bgp then [ "bgp" ] else []) @ List.filter_map protocol root
  |> List.sort_uniq String.compare
  |> List.iter validate;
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
            List.iter
              (function
                | "value", Symbol [ "root.filter" ]
                  when scope.id = "policy" && f.name = "filter" -> ()
                | _, Symbol targets
                  when List.for_all (fun target -> List.mem target tables) targets
                       && List.mem scope.id blocks -> ()
                | key, (Symbol _ | Optional_arg { item = Symbol _; _ })
                  when scope.id <> "root" || key <> "from" || Option.is_none (body f) ->
                  Source.fail
                    "unsupported BIRD symbol reference in %s.%s"
                    (form_id scope f)
                    key
                | _ -> ())
              f.args;
            if uses_constant f && not (List.mem scope.id blocks)
            then Source.fail "unsupported BIRD integer reference in %s" (form_id scope f))
         scope.forms)
    (data schema).scopes;
  (* ordinary declarations and generated names have distinct default positions *)
  let phase (f : form) =
    match f.name with
    | "function" -> 1
    | "filter" -> 2
    | name when String.starts_with ~prefix:"anonymous-" name -> 4
    | _ when Option.is_some (body f) && body f <> Some "device" -> 3
    | _ -> 0
  in
  ignore
    (List.fold_left
       (fun last f ->
          let current = phase f in
          if current < last
          then Source.fail "invalid BIRD declaration order at root.%s" f.name;
          current)
       0
       root);
  if
    List.exists (fun id -> List.exists uses_constant (scope schema id).forms) blocks
    || List.exists (fun (f : form) -> f.name = "define") root
  then (
    let define = declaration "define" in
    match List.remove_assoc "name" define.args with
    | [ ("value", Integer _) ] -> ()
    | _ -> Source.fail "expected an integer BIRD definition");
  let single scope name =
    let f = require scope name in
    if f.cardinality <> Optional || Option.is_some f.identity
    then Source.fail "expected a single BIRD setting at %s.%s" scope name;
    f.args
  in
  if bgp
  then (
    ignore (single "bgp" "neighbor");
    slot (require "bgp" "ipv4") "value" (Block "bgp.channel"));
  let check_channel id (f : form) =
    if
      List.exists
        (function
          | _, Block _ -> true
          | _ -> false)
        f.args
    then (
      match single id f.name with
      | [ ("value", Block target) ] when id <> "bgp" && target = "channel" -> ()
      | [ ("value", Block target) ]
        when id = "bgp"
             && target
                =
                if List.mem f.name [ "flow4"; "flow6" ] then "bgp.flow" else "bgp.channel"
        -> ()
      | _ -> Source.fail "unexpected BIRD channel %s.%s" id f.name)
  in
  List.iter (fun id -> List.iter (check_channel id) (scope schema id).forms) protocols;
  let fn = declaration "function" in
  slot fn "args" Parameters;
  slot fn "vars" Locals;
  slot fn "exec" (Commands Return);
  let filter = declaration "filter" in
  slot filter "vars" Locals;
  slot filter "exec" (Commands Decision);
  let check_references channel =
    (match single channel "table" with
     | [ ("value", Symbol targets) ] when targets = tables -> ()
     | _ -> Source.fail "expected a BIRD table reference in %s.table" channel);
    List.iter
      (fun name ->
         match single channel name with
         | [ ("value", Or_token { item = Variant "policy"; _ }) ] -> ()
         | _ -> Source.fail "expected a filter reference in %s.%s" channel name)
      [ "import"; "export" ]
  in
  slot (require "policy" "filter") "value" (Symbol [ "root.filter" ]);
  List.iter check_references channels
;;

(* an include or a statement tree can depend on previous declarations *)
let order language scope =
  let positional (f : form) =
    f.cardinality = Many
    &&
    match language, f.name with
    | ("bind" | "bird"), "include" | "bird", "statements" -> true
    | _ -> false
  in
  if List.exists positional scope.forms then Some "order" else None
;;

(* these keys trigger coercion when Nix encodes the ordered document as JSON *)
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
    match Polyglot_nixos.Binding.select schema with
    | Ok _ -> Some [ "services"; t.language; "settings" ]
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
    match order t.language s with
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
        match owner, f.identity, f.cardinality with
        | Some _, _, _ -> parent
        | None, Some _, _ -> path @ [ "<name>" ]
        | None, None, Many -> path @ [ "*" ]
        | None, None, Optional -> path
      in
      let rec child plan = function
        | arg, (Optional_arg { item; _ } | Or_token { item; _ }) -> child plan (arg, item)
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
      List.fold_left child plan f.args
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
           (fun (_, rules) ->
              List.iter (fun p -> document_key "production tag" p.tag) rules)
           g.rules)
      t.grammar;
    let fields = List.fold_left add_scope Fields.empty t.scopes in
    if t.language = "bird" && t.root = "root"
    then check_scheduler schema
    else if Option.is_some resolver
    then Source.fail "unexpected BGP resolver";
    if t.language = "bind" && t.root = "named"
    then (
      match
        List.find_opt (fun (f : form) -> f.name = "options") (scope schema t.root).forms
      with
      | Some { cardinality = Optional; args = [ ("value", Block "options") ]; _ } -> ()
      | _ -> Source.fail "expected a single named.options block");
    let fields = walk [] fields [] true (scope schema t.root) in
    { fields; resolver })
;;

let controls schema plan s =
  let t = data schema in
  let order =
    match order t.language s with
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
