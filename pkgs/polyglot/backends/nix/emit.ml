let runtime = [%blob "runtime.nix"]
let program = [%blob "program.nix"]

let library =
  {|{ lib }:
import ./runtime.nix {
  inherit lib;
  schema = lib.importJSON ./schema.json;
}
|}
;;

let service =
  {|import ./binding.nix {
  runtime = import ./runtime.nix;
  schema = builtins.fromJSON (builtins.readFile ./schema.json);
}
|}
;;

let files ?binding schema =
  let open Polyglot in
  let entry =
    match binding with
    | None -> [ "default.nix", library ]
    | Some source -> [ "default.nix", service; "binding.nix", source ]
  in
  let entry =
    match (Schema.data schema).program with
    | None -> entry
    | Some _ -> ("program.nix", program) :: entry
  in
  ("schema.json", Json.encode (Schema_json.encode schema))
  :: ("runtime.nix", runtime)
  :: entry
;;
