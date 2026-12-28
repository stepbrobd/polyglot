open Polyglot
open Schema

let path scope (form : form) =
  match scope.id, String.split_on_char '-' form.name with
  | "root", "global" :: (("debug" | "watchdog") as group) :: (_ :: _ as parts) ->
    [ group; String.concat "-" parts ]
  | "root", "global" :: (_ :: _ as parts) -> [ String.concat "-" parts ]
  | "root", (("protocol" | "template" | "anonymous" | "syntax") :: _ :: _ as parts) ->
    parts
  | "root", "table" :: (_ :: _ as family) -> [ "table"; String.concat "-" family ]
  | ("static" | "bgp.channel"), [ "igp"; "table"; family ] -> [ "igp-table"; family ]
  | "bgp", [ "local"; (("as" | "address" | "port") as what) ] -> [ "local"; what ]
  | _ -> [ form.name ]
;;

let notice = function
  | "bgp.password" ->
    Some
      "Use public test values only. BIRD settings enter the Nix store and can appear in \
       build logs."
  | _ -> None
;;

let sequence scope (form : form) =
  match scope.id, form.cardinality, form.assigns with
  | ("bgp" | "root"), Many, Some _ -> Some "updates"
  | _ -> None
;;

(* these are the slot contracts used by the scheduler *)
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
  let rec symbolic = function
    | Integer_expr _ -> true
    | Optional_arg { item; _ } | Or_token { item; _ } -> symbolic item
    | _ -> false
  in
  let filter_types = Symbol [ "root.filter"; "root.syntax-filter" ] in
  let durations = [ "duration"; "duration.microseconds"; "duration.gc" ] in
  let uses_constant (f : form) = List.exists (fun (_, k) -> symbolic k) f.args in
  List.iter
    (fun scope ->
       List.iter
         (fun (f : form) ->
            List.iter
              (function
                | "value", kind
                  when scope.id = "policy" && f.name = "filter" && kind = filter_types ->
                  ()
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
            if
              uses_constant f
              && (not (List.mem scope.id blocks || List.mem scope.id durations))
              && not (scope.id = "root" && String.starts_with ~prefix:"global-" f.name)
            then Source.fail "unsupported BIRD integer reference in %s" (form_id scope f))
         scope.forms)
    (data schema).scopes;
  (* ordinary declarations and generated names have distinct default positions *)
  let phase (f : form) =
    match f.name with
    | "function" | "syntax-function" -> 1
    | "filter" | "syntax-filter" -> 2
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
    List.exists (fun s -> List.exists uses_constant s.forms) (data schema).scopes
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
  let callable name =
    let f = declaration name in
    if List.mem_assoc "__functor" f.args
    then Source.fail "reserved Nix application field in root.%s" name;
    f
  in
  let fn = callable "function" in
  slot fn "args" Parameters;
  slot fn "vars" Locals;
  slot fn "exec" (Commands Return);
  let filter = callable "filter" in
  slot filter "vars" Locals;
  slot filter "exec" (Commands Decision);
  let grammar name =
    let f = callable name in
    slot f "exec" (Series { scope = "instruction"; separator = "\n"; terminator = "" });
    f
  in
  ignore (grammar "syntax-filter");
  slot
    (grammar "syntax-function")
    "args"
    (optional (Series { scope = "parameter"; separator = "; "; terminator = "" }));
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
  slot (require "policy" "filter") "value" filter_types;
  List.iter check_references channels
;;

let check schema = if (data schema).root = "root" then check_scheduler schema

let layout : Presentation.t =
  { path; notice; sequence; positional = [ "include"; "statements" ]; check }
;;
