open Polyglot

type host =
  | Bind
  | Bird of int option

type input =
  | Source_tree of host * string
  | Saved of string

type target =
  | Schema
  | Docs
  | Nix
  | Nixos

let ( let* ) = Result.bind

let input host source schema =
  match host, source, schema with
  | Some host, Some dir, None -> Ok (Source_tree (host, dir))
  | None, None, Some file -> Ok (Saved file)
  | _ -> Error "provide either --host and --source together or --schema alone"
;;

let load input =
  let* route = input in
  match route with
  | Source_tree (host, dir) ->
    let read =
      match host with
      | Bind -> Polyglot_bind.Frontend.read
      | Bird major -> Polyglot_bird.Frontend.read ?major
    in
    let* candidate = read dir in
    Schema.check candidate
  | Saved file ->
    let* json = Json.read file in
    Schema_json.decode json
;;

let files schema = function
  | Schema -> Ok [ "schema.json", Json.encode (Schema_json.encode schema) ]
  | Docs -> Ok [ "options.json", Json.encode (Polyglot_docs.Index.options schema) ]
  | Nix -> Ok (Polyglot_nix.Emit.files schema)
  | Nixos ->
    let* binding = Polyglot_nixos.Binding.select schema in
    Ok (Polyglot_nix.Emit.files ~binding schema)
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

let inspect input path =
  let* schema = load input in
  let* report =
    match path with
    | None -> Ok (Polyglot_docs.Index.inventory schema)
    | Some path ->
      let* values = Json.read path in
      let programs = ref [] in
      let visit at names spec body =
        programs := Polyglot_docs.Effects.program at names spec body :: !programs
      in
      let* _ = Polyglot_native.Render.document ~visit schema values in
      Ok (`Assoc [ "programs", `List (List.rev !programs) ])
  in
  print_string (Json.encode report);
  Ok ()
;;

let render input path =
  let* schema = load input in
  let* values = Json.read path in
  let* fragment = Polyglot_native.Render.document schema values in
  if fragment <> "" then print_endline fragment;
  Ok ()
;;
