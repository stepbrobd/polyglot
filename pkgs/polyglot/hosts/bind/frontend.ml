open Polyglot

let zone_form ~docs ~origins ?review ?identity kind fields tag =
  let open Schema in
  form
    ?identity
    ~cardinality:Many
    ?docs:(docs "zone")
    ~origins
    ?review
    ("zone-" ^ kind)
    ([ "name", Matches.astring; "class", Schema.optional ~prefix:" " Word ]
     @ fields
     @ [ "body", Block ("zone." ^ kind) ])
    ([ Literal "zone "; Argument "name"; Argument "class"; Literal " {\n" ]
     @ tag
     @ [ Argument "body"; Literal "\n};" ])
;;

let zone ~docs rows (kind, (header : _ Export.row)) =
  let open Schema in
  let scope = Export.Zone kind in
  let discriminator = if kind = "in-view" then "in-view" else "type" in
  let entries = rows scope in
  let row = Export.find scope discriminator (List.map fst entries) in
  let descriptor : Discovery.descriptor = List.assoc row entries in
  if descriptor.flags <> [] then Source.fail "disabled zone discriminator for %s" kind;
  let fields, tag, value =
    match kind, descriptor.codec with
    | "in-view", String ->
      ( [ "view", Matches.astring ]
      , [ Literal "in-view "; Argument "view"; Literal ";\n" ]
      , Matches.astring )
    | _, Enum values -> [], [ Literal ("type " ^ kind ^ ";\n") ], Enum values
    | _ -> Source.fail "unexpected zone discriminator for %s" kind
  in
  let clause =
    form
      ~origins:[ row.origin ]
      discriminator
      [ "value", value ]
      [ Literal (discriminator ^ " "); Argument "value"; Literal ";" ]
  in
  ( zone_form ~docs ~origins:[ header.origin; row.origin ] ~identity:"name" kind fields tag
  , clause )
;;

(* an explicit or included discriminator admits fields from any zone type
   but their argument types must agree across the exports *)
let zone_block discriminators scopes =
  let open Schema in
  let add acc (f : form) =
    match List.assoc_opt f.name acc with
    | None -> (f.name, f) :: acc
    | Some previous ->
      if { f with origins = [] } <> { previous with origins = [] }
      then Source.fail "conflicting zone signatures for %s" f.name;
      let origins = List.sort_uniq compare (previous.origins @ f.origins) in
      (f.name, { f with origins }) :: List.remove_assoc f.name acc
  in
  let forms =
    List.filter (fun s -> String.starts_with ~prefix:"zone." s.id) scopes
    |> List.concat_map (fun s -> s.forms)
    |> List.append discriminators
    |> List.fold_left add []
    |> List.sort compare
    |> List.map snd
  in
  { id = "zone.block"; forms }
;;

let alternatives zones scopes excluded registrations =
  let open Schema in
  let forms scope =
    let s = List.find (fun s -> s.id = scope) scopes in
    List.map (fun (f : form) -> f.name, form_id s f) s.forms
  in
  let account ((scope, name), desc, entry) =
    let declarations label =
      [ "named"; "view" ] |> List.filter_map (fun s -> List.assoc_opt label (forms s))
    in
    let local = forms scope in
    let state : Inventory.projection =
      match Discovery.unavailable desc, List.assoc_opt name local with
      | Some _, Some _ -> Source.fail "unavailable BIND constructor %s.%s" scope name
      | Some why, None -> Outside why
      | None, Some id -> Constructor [ id ]
      | None, None when name = "zone" && List.mem scope [ "named"; "view" ] ->
        Constructor
          (List.filter_map (fun (f : form) -> List.assoc_opt f.name local) zones)
      | None, None ->
        (match List.find_opt (fun e -> (e.scope, e.name) = (scope, name)) excluded with
         | None -> Source.fail "unaccounted BIND registration %s.%s" scope name
         | Some { reason = "scope discriminator"; _ } ->
           Constructor
             (("zone.block." ^ name)
              :: declarations ("zone-" ^ String.sub scope 5 (String.length scope - 5)))
         | Some e -> Gap e.reason)
    in
    Inventory.project entry state
  in
  List.map account (Lazy.force registrations)
;;

let read ~descriptors root =
  Source.protect (fun () ->
    let source = Source.create root in
    let bytes = In_channel.with_open_bin descriptors In_channel.input_all in
    let configured = Yojson.Safe.from_string ~fname:descriptors bytes in
    let descriptor_origin =
      let last =
        String.fold_left
          (fun n c -> if c = '\n' then n + 1 else n)
          (if String.ends_with ~suffix:"\n" bytes then 0 else 1)
          bytes
      in
      Schema.origin "descriptors.json" ~last 1
    in
    let named = C_source.read source "lib/isccfg/namedconf.c" in
    (* the grammar files omit some clauses. The probe is the only evidence without a table row *)
    let origin scope name =
      (match (scope : Export.scope) with
       | Named -> Some "namedconf"
       | Options -> Some "options"
       | View -> Some "view"
       | Zone _ -> Some "zone"
       | Nested _ -> None)
      |> Fun.flip Option.bind (fun set -> C_source.clause named set name)
      |> Option.value ~default:descriptor_origin
    in
    let Discovery.{ version; scopes; rows; headers; registrations } =
      Discovery.configured ~origin source configured
    in
    Recipe.check_version version;
    let parser = C_source.read source "lib/isccfg/parser.c" in
    let network = Matches.networks source parser in
    let docs = Manual.read ~version source in
    (* the name alone does not distinguish hint and redirect zones *)
    let block =
      zone_form
        ~docs
        ~origins:[ C_source.origin parser "cfg_parse_mapbody" ]
        ~review:
          "Use explicit blocks for repeated names, aliases, late or included type and \
           in-view clauses. BIND checks the combined clauses and enclosing view."
        "block"
        []
        []
    in
    let zones, discriminators = List.map (zone ~docs rows) headers |> List.split in
    let zones = zones @ [ block ] in
    let project scope =
      match scope with
      | Export.Named | View ->
        let config =
          List.filter (fun (row, _) -> row.Export.name <> "zone") (rows scope)
        in
        let s, excluded = Recipe.project ~docs ~network scope config in
        let available, blocked =
          List.partition
            (fun (f : Schema.form) -> scope = View || f.name <> "zone-in-view")
            zones
        in
        let omit (f : Schema.form) =
          Schema.
            { scope = s.id
            ; name = f.name
            ; reason = "in-view requires an earlier view"
            ; count = 1
            ; origin = List.hd f.origins
            }
        in
        Schema.{ s with forms = s.forms @ available }, List.map omit blocked @ excluded
      | _ -> Recipe.project ~docs ~network scope (rows scope)
    in
    let descriptors = List.concat_map rows scopes in
    let choices =
      Fields.text_scopes descriptors
      @ Fields.products descriptors
      @ Callbacks.scopes ~named ~parser descriptors
      @ Callbacks.continuation parser
    in
    let scopes, excluded = List.split (List.map project scopes) in
    let scopes = Callbacks.maps source ~parser scopes in
    let scopes =
      (zone_block discriminators scopes :: scopes)
      @ Matches.scopes ~docs ~parser ~network
      @ Fields.scopes ~docs ~parser ~named
      @ choices
    in
    Discovery.verify source configured;
    let excluded = List.concat excluded in
    ( Schema.
        { language = "bind"
        ; version
        ; compiler = Version.value
        ; url = Some ("https://github.com/isc-projects/bind9/blob/v" ^ version)
        ; files = ("descriptors.json", Source.digest bytes) :: Source.files source
        ; root = "named"
        ; identifier = None
        ; grammar = None
        ; resolve = None
        ; scopes
        ; excluded
        }
    , lazy (alternatives zones scopes excluded registrations) ))
;;
