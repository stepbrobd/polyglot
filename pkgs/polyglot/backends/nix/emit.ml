let runtime = [%blob "runtime.nix"]
let bird = [%blob "presentations/bird/default.nix"]
let calls = [%blob "presentations/bird/calls.nix"]
let names = [%blob "presentations/bird/names.nix"]
let resolve = [%blob "presentations/bird/resolve.nix"]
let program = [%blob "program.nix"]
let syntax = [%blob "syntax.nix"]
let constructors = [%blob "constructors.nix"]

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

let files ?binding plan schema =
  let open Polyglot in
  let data = Schema.data schema in
  let scheduler, assets =
    match data.language, data.root with
    | "bird", "root" ->
      let scheduler =
        "presentation.order = import ./bird.nix; presentation.calls = import \
         ./calls.nix; "
      in
      let files = [ "bird.nix", bird; "names.nix", names; "calls.nix", calls ] in
      (match Plan.resolver plan with
       | Some Bgp ->
         ( scheduler ^ "resolvers.bgp = import ./resolve.nix; "
         , ("resolve.nix", resolve) :: files )
       | None -> scheduler, files)
    | _ -> "", []
  in
  let api =
    Printf.sprintf
      "args: import ./runtime.nix (args // { %splan = args.lib.importJSON ./nix.json; })"
      scheduler
  in
  let entry =
    match binding with
    | None -> [ "default.nix", library api ]
    | Some source ->
      [ "default.nix", service api; "binding.nix", source; "lib.nix", library api ]
  in
  let assets =
    match data.program with
    | None -> assets
    | Some _ -> ("program.nix", program) :: assets
  in
  let assets =
    match data.grammar with
    | None -> assets
    | Some _ -> ("syntax.nix", syntax) :: ("constructors.nix", constructors) :: assets
  in
  ("schema.json", Json.encode (Schema_json.encode schema))
  :: ("nix.json", Json.encode (Plan.encode schema plan))
  :: ("runtime.nix", runtime)
  :: (entry @ assets)
;;
