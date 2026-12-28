open Polyglot
open Document

let program at lookup literal { spec; body } =
  let place = function
    | Program.Local _ -> ()
    | Attribute name -> literal at name
  in
  let rec expression : Program.expression -> unit = function
    | Call (name, args) ->
      if List.mem name body.parameters || List.mem name body.locals
      then Source.fail "%s calls local variable %s" at name;
      let fn = lookup at name in
      let check fn =
        match fn.form.name, List.assoc_opt "exec" fn.args with
        | "function", Some (Commands { body; _ }) ->
          if List.compare_lengths body.parameters args <> 0
          then Source.fail "%s calls %s with the wrong number of arguments" at name
        | _ -> Source.fail "%s requires a function named %s" at name
      in
      Option.iter check fn;
      List.iter expression args
    | Binary (_, left, right) ->
      expression left;
      expression right
    | Read target -> place target
    | Number _ -> ()
  in
  List.iter
    (function
      | Program.Assign (target, expr) ->
        place target;
        expression expr
      | Return_value expr ->
        List.iter
          (function
            | Schema.Literal s -> literal at s
            | Argument _ -> ())
          spec.return_value;
        expression expr
      | Exit key -> literal at (List.assoc key spec.exits))
    body.commands
;;

(* IPv4 uses mapped IPv6 addresses, so even 0.0.0.0 is nonzero *)
let nonzero ip =
  not
    (String.contains ip ':'
     && String.for_all
          (function
            | '0' | '.' | ':' -> true
            | _ -> false)
          ip)
;;

(* these forms can declare names that the document does not show *)
let opaque item = List.mem item.form.name [ "include"; "declarations"; "splice" ]

(* a fragment may refer to a definition supplied by its enclosing file *)
let declarations doc =
  let names = Hashtbl.create 16 in
  let device = ref false in
  let addresses = Hashtbl.create 16 in
  let builtins = [ "master4", "table-ipv4"; "master6", "table-ipv6" ] in
  let declared =
    List.filter_map
      (fun item ->
         match Option.bind item.form.identity (Fun.flip List.assoc_opt item.args) with
         | Some (Identifier name) -> Some name
         | _ -> None)
      doc.items
  in
  let closed = not (List.exists opaque doc.items) in
  let lookup at name =
    let found = Hashtbl.find_opt names name in
    if Option.is_none found && (closed || List.mem name declared)
    then Source.fail "%s requires a prior declaration of %s" at name;
    found
  in
  let symbol at name =
    match List.assoc_opt name builtins with
    | Some kind -> Some kind
    | None ->
      let kind item =
        match String.split_on_char '-' item.form.name with
        | "anonymous" :: parts -> String.concat "-" parts
        | _ -> item.form.name
      in
      Option.map kind (lookup at name)
  in
  let check_table channel item =
    match item.form.name, List.assoc_opt "value" item.args with
    | ("table" | "base-table"), Some (Identifier name) ->
      let network =
        match item.form.name, String.split_on_char '-' channel with
        | "base-table", [ "flow4" ] -> "ipv4"
        | "base-table", [ "flow6" ] -> "ipv6"
        | _, [ family; ("multicast" | "mpls") ] -> family
        | _ -> channel
      in
      (match symbol item.at name with
       | Some kind when kind <> "table-" ^ network ->
         Source.fail "%s requires a %s table, got %s" item.at network name
       | _ -> ())
    | _ -> ()
  in
  (* a symbol defined earlier changes the token returned by the scanner *)
  let word = Re.Perl.compile_pat "[A-Za-z_][A-Za-z_0-9]*" in
  let identifier = Re.Perl.compile_pat "^[A-Za-z_][A-Za-z_0-9]*$" in
  let locals = Hashtbl.create 8 in
  let bind at name =
    if Hashtbl.mem locals name then Source.fail "%s repeats local %s" at name;
    Hashtbl.add locals name ()
  in
  let keyword at name =
    if Hashtbl.mem locals name || Hashtbl.mem names name
    then Source.fail "%s uses shadowed BIRD keyword %s" at name
  in
  let literal at text = List.iter (keyword at) (Re.matches word text) in
  (* names bound inside a tree. BIRD checks where their scopes end *)
  let bound = Hashtbl.create 8 in
  let unquote name =
    match String.split_on_char '\'' name with
    | [ ""; name; "" ] -> name
    | _ -> name
  in
  (* the scanner knows a symbol only after its declaration. A name that this document
     never declares can still come from BIRD or an included file *)
  let known at ~called name =
    if Hashtbl.mem locals name
    then (if called then Source.fail "%s calls local variable %s" at name)
    else if
      List.mem name declared
      && not
           (Hashtbl.mem names name
            || Hashtbl.mem bound name
            || List.mem_assoc name builtins)
    then ignore (lookup at name)
  in
  (* the first word after a dot belongs to the method scope *)
  let rec phrase at = function
    | [] -> ()
    | { Schema.terminal = None; spelling = "." } :: _ :: tail -> phrase at tail
    | { terminal; spelling } :: tail ->
      (match terminal, tail with
       | None, _ -> if Re.execp identifier spelling then keyword at spelling
       | Some "CF_SYM_UNDEFINED", _ -> Hashtbl.replace bound (unquote spelling) ()
       | Some "CF_SYM_KNOWN", { terminal = None; spelling = "(" } :: _ ->
         known at ~called:true (unquote spelling)
       | Some "CF_SYM_KNOWN", _ -> known at ~called:false (unquote spelling)
       | Some _, _ -> ());
      phrase at tail
  in
  let rec check_argument item (slot, value) =
    let at = item.at ^ "." ^ slot in
    let rec check (kind : Schema.kind) =
      match value, kind with
      | Omitted, _ -> ()
      | _, Optional_arg { item; prefix; suffix } ->
        literal at prefix;
        literal at suffix;
        check item
      | Boolean { value; yes; no }, _ -> literal at (if value then yes else no)
      | Phrase words, _ -> phrase at words
      | Token name, Enum _ -> literal at name
      | Token name, Or_token { tokens; _ } when List.mem name tokens -> literal at name
      | _, Or_token { item; _ } -> check item
      | Identifier name, Symbol targets ->
        (match symbol at name with
         | Some kind when not (List.mem (doc.scope.id ^ "." ^ kind) targets) ->
           Source.fail "%s cannot reference %s of kind %s" at name kind
         | _ -> ())
      | Identifier name, Integer_expr ranges ->
        let check binding =
          match binding.form.name, List.assoc_opt "value" binding.args with
          | "define", Some (Integer n) ->
            if not (List.exists (fun (lo, hi) -> lo <= n && n <= hi) ranges)
            then Source.fail "%s constant %s is outside the permitted range" at name
          | _ -> Source.fail "%s requires an integer definition of %s" at name
        in
        Option.iter check (lookup at name)
      | Variant choice, _ -> check_arguments choice
      | Series { entries; _ }, Series { scope; _ } ->
        let visit entry =
          check_arguments entry;
          (* an initializer is scanned before the new variable is bound *)
          match scope, List.assoc_opt "name" entry.args with
          | ("parameter" | "instruction"), Some (Identifier name) -> bind entry.at name
          | _ -> ()
        in
        List.iter visit entries
      | Block nested, _ ->
        if List.mem nested.scope.id [ "channel"; "bgp.channel"; "bgp.flow" ]
        then List.iter (check_table item.form.name) nested.items;
        List.iter check_arguments nested.items
      | (Parameters p | Locals p), _ ->
        let formals =
          match value with
          | Parameters _ -> p.body.parameters
          | _ -> p.body.locals
        in
        List.iter
          (fun name ->
             keyword at p.spec.scalar;
             bind at name)
          formals
      | Commands p, _ -> program at lookup literal p
      | _ -> ()
    in
    check (List.assoc slot item.form.args)
  and check_arguments item =
    check_header item;
    List.iter (check_argument item) item.args
  and check_header item =
    List.iter
      (function
        | Schema.Literal s -> literal item.at s
        | Argument _ -> ())
      item.form.emit
  in
  let check_copy assigned_name item =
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
    if inherited || Option.fold ~none:false ~some:nonzero assigned
    then Option.iter (fun name -> Hashtbl.add addresses name ()) assigned_name
  in
  let counters = Hashtbl.create 2 in
  let rec fresh prefix =
    let n = 1 + Option.value ~default:0 (Hashtbl.find_opt counters prefix) in
    Hashtbl.replace counters prefix n;
    let name = prefix ^ string_of_int n in
    if Hashtbl.mem names name then fresh prefix else name
  in
  let declaration item =
    Hashtbl.clear locals;
    Hashtbl.clear bound;
    if String.ends_with ~suffix:"-device" item.form.name
    then (
      if !device then Source.fail "%s repeats a device declaration" item.at;
      device := true);
    let assigned_name =
      match item.form.identity with
      | Some key ->
        (match List.assoc key item.args with
         | Identifier name -> Some name
         | _ -> Source.fail "%s expected an identifier for %s" item.at key)
      (* an opaque form can take a generated name first *)
      | None when closed && String.starts_with ~prefix:"anonymous-" item.form.name ->
        Some (fresh (List.hd (List.rev (String.split_on_char '-' item.form.name))))
      | None -> None
    in
    let bind () =
      Option.iter
        (fun name ->
           if Hashtbl.mem names name
           then Source.fail "%s repeats BIRD name %s" item.at name;
           (match List.assoc_opt name builtins with
            | Some kind when kind <> item.form.name ->
              Source.fail "%s conflicts with BIRD table %s" item.at name
            | _ -> ());
           Hashtbl.add names name item)
        assigned_name
    in
    (* a name enters scope before its body, but after the parent of a protocol and
       the value of a constant *)
    let outside, inside =
      match item.form.name with
      | "define" | "syntax-define" -> item.args, []
      | _ -> List.partition (fun (slot, _) -> slot = "from") item.args
    in
    check_header item;
    List.iter (check_argument item) outside;
    bind ();
    List.iter (check_argument item) inside;
    if String.ends_with ~suffix:"-bgp" item.form.name then check_copy assigned_name item;
    assigned_name, item
  in
  Source.protect (fun () ->
    if doc.scope.id = "root" then List.map declaration doc.items else [])
;;
