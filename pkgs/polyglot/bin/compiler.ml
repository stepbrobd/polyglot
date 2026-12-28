open Polyglot

type prepared =
  | Bird of int option
  | Caddy
  | Openntpd

let readers = function
  | Bird major -> Polyglot_bird.Discovery.read ?major, Polyglot_bird.Frontend.read ?major
  | Caddy -> Polyglot_caddy.Discovery.read, Polyglot_caddy.Frontend.read
  | Openntpd -> Polyglot_openntpd.Discovery.read, Polyglot_openntpd.Frontend.read
;;

type host =
  | Bind
  | Prepared of prepared

type input =
  | Bind_tree of string * string
  | Tree of prepared * string
  | Saved of string

type target =
  | Schema
  | Docs
  | Nix
  | Nixos

let ( let* ) = Result.bind

let input host source schema descriptors =
  match host, source, schema, descriptors with
  | Some Bind, Some dir, None, Some metadata -> Ok (Bind_tree (dir, metadata))
  | Some Bind, Some _, None, None ->
    Error "BIND generation requires --descriptors from the matching library"
  | Some (Prepared host), Some dir, None, None -> Ok (Tree (host, dir))
  | None, None, Some file, None -> Ok (Saved file)
  | _, _, _, Some _ -> Error "--descriptors requires --host bind and --source"
  | _ -> Error "provide either --host and --source together or --schema alone"
;;

let project input =
  let check (candidate, cases) =
    let* schema = Schema.check candidate in
    Ok (schema, Some cases)
  in
  let* route = input in
  match route with
  | Bind_tree (dir, descriptors) ->
    let* candidate = Polyglot_bind.Frontend.read ~descriptors dir in
    check candidate
  | Tree (host, dir) ->
    let _, read = readers host in
    let* candidate = read dir in
    check candidate
  | Saved file ->
    let* json = Json.read file in
    let* schema = Schema_json.decode json in
    Ok (schema, None)
;;

let load input = Result.map fst (project input)

let nix_plan schema =
  let open Polyglot_nix.Plan in
  let resolver = if Polyglot_bird.Resolve.supported schema then Some Bgp else None in
  make ?resolver schema
;;

let files schema target =
  match target with
  | Schema -> Ok [ "schema.json", Json.encode (Schema_json.encode schema) ]
  | Docs ->
    let* plan = nix_plan schema in
    Ok [ "options.json", Json.encode (Polyglot_docs.Index.options plan schema) ]
  | Nix | Nixos ->
    let* plan = nix_plan schema in
    let* binding =
      if target = Nixos
      then
        Result.map
          (fun (b : Polyglot_nixos.Binding.t) -> Some b.source)
          (Polyglot_nixos.Binding.select schema)
      else Ok None
    in
    Ok (Polyglot_nix.Emit.files ?binding plan schema)
;;

let rec mkdir path =
  if not (Sys.file_exists path)
  then (
    let parent = Filename.dirname path in
    if parent <> path then mkdir parent;
    Sys.mkdir path 0o755)
;;

(* a single rename publishes the checked schema and its matching runtime together *)
let publish dir files =
  Source.protect (fun () ->
    if Sys.file_exists dir && ((not (Sys.is_directory dir)) || Sys.readdir dir <> [||])
    then Source.fail "expected an empty output directory, got %S" dir;
    let parent = Filename.dirname dir in
    mkdir parent;
    let temp = Filename.temp_dir ~temp_dir:parent ~perms:0o755 ".polyglot-" "" in
    let path name = Filename.concat temp name in
    let write (name, content) =
      Out_channel.with_open_bin (path name) (fun oc -> output_string oc content)
    in
    try
      List.iter write files;
      Sys.rename temp dir
    with
    | exn ->
      Sys.readdir temp |> Array.iter (fun name -> Sys.remove (path name));
      Sys.rmdir temp;
      raise exn)
;;

let generate input scope target dir =
  let* schema = load input in
  let* schema =
    match scope with
    | None -> Ok schema
    | Some id -> Schema.select schema id
  in
  let* files = files schema target in
  publish dir files
;;

let print_report report =
  print_string (Json.encode report);
  Ok ()
;;

let inventory host source descriptors =
  let* evidence =
    match host, descriptors with
    | Bind, None -> Polyglot_bind.Discovery.read source
    | Bind, Some path ->
      let* configured = Json.read path in
      Polyglot_bind.Discovery.read ~configured source
    | Prepared host, None ->
      let discover, _ = readers host in
      discover source
    | Prepared _, Some _ -> Error "--descriptors requires --host bind"
  in
  print_report (Inventory.encode evidence)
;;

let diff left right =
  let load path =
    let* value = Json.read path in
    match value with
    | `Assoc fields when List.mem_assoc "inventory" fields ->
      let* t = Inventory.decode value in
      Ok (`Evidence, t)
    | `Assoc fields when List.mem_assoc "inspection" fields ->
      let* t = Polyglot_docs.Index.snapshot value in
      Ok (`Projection (List.mem_assoc "alternatives" fields), t)
    | _ ->
      let* schema = Schema_json.decode value in
      let* t = Inventory.of_schema schema in
      Ok (`Schema, t)
  in
  let* kind, before = load left in
  let* other, after = load right in
  match kind, other with
  | `Projection a, `Projection b when a <> b ->
    Error "compare two source inspections or two schema inspections"
  | _ when kind <> other ->
    Error "compare two inventories, two schemas or two inspection reports"
  | _ ->
    let* report = Inventory.diff before after in
    print_report report
;;

let document schema values =
  let* doc = Document.decode schema values in
  let* () =
    match (Schema.data schema).language with
    | "bird" -> Result.map (Fun.const ()) (Polyglot_bird.References.declarations doc)
    | _ -> Ok ()
  in
  Ok doc
;;

let inspect input path =
  let* schema, cases = project input in
  let* report =
    match path with
    | None ->
      let* plan = nix_plan schema in
      Source.protect (fun () -> Polyglot_docs.Index.inventory ?cases plan schema)
    | Some path ->
      let* values = Json.read path in
      let programs = ref [] in
      let signature =
        match (Schema.data schema).language with
        | "bird" -> Polyglot_bird.Declarations.signature
        | _ -> Fun.const None
      in
      let visit entry =
        Option.iter
          (fun p -> programs := p :: !programs)
          (Polyglot_docs.Effects.program signature entry)
      in
      let* document = document schema values in
      Document.iter visit document;
      Ok (`Assoc [ "programs", `List (List.rev !programs) ])
  in
  print_report report
;;

let resolve input path =
  let* schema = load input in
  let* values = Json.read path in
  let* doc = Document.decode schema values in
  let* report =
    match (Schema.data schema).language, doc.scope.id with
    | "bird", "root" -> Polyglot_bird.Resolve.run doc
    | language, scope ->
      Error (Printf.sprintf "no resolution operation for %s.%s" language scope)
  in
  print_report report
;;

let render input path =
  let* schema = load input in
  let* values = Json.read path in
  let* document = document schema values in
  let fragment = Polyglot_native.Render.document document in
  print_string fragment;
  if fragment <> "" && not (String.ends_with ~suffix:"\n" fragment) then print_newline ();
  Ok ()
;;
