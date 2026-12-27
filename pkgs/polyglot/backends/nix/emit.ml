let runtime = [%blob "runtime.nix"]
let bird = [%blob "presentations/bird/default.nix"]
let program = [%blob "program.nix"]

let library api =
  Printf.sprintf
    {|{ lib }:
(%s) {
  inherit lib;
  schema = lib.importJSON ./schema.json;
}
|}
    api
;;

let service api =
  Printf.sprintf
    {|import ./binding.nix {
  runtime = %s;
  schema = builtins.fromJSON (builtins.readFile ./schema.json);
}
|}
    api
;;

let files ?binding schema =
  let open Polyglot in
  let data = Schema.data schema in
  let api, assets =
    match data.language, data.root with
    | "bird", "root" ->
      ( "args: import ./runtime.nix (args // { presentation = import ./bird.nix; })"
      , [ "bird.nix", bird ] )
    | _ -> "import ./runtime.nix", []
  in
  let entry =
    match binding with
    | None -> [ "default.nix", library api ]
    | Some source -> [ "default.nix", service api; "binding.nix", source ]
  in
  let assets =
    match data.program with
    | None -> assets
    | Some _ -> ("program.nix", program) :: assets
  in
  ("schema.json", Json.encode (Schema_json.encode schema))
  :: ("runtime.nix", runtime)
  :: (entry @ assets)
;;
