let runtime = [%blob "runtime.nix"]
let bird = [%blob "presentations/bird/default.nix"]
let resolve = [%blob "presentations/bird/resolve.nix"]
let program = [%blob "program.nix"]
let syntax = [%blob "syntax.nix"]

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

let files ?binding ~peers plan schema =
  let open Polyglot in
  let data = Schema.data schema in
  let scheduler, assets, query =
    match data.language, data.root with
    | "bird", "root" when peers ->
      ( "presentation = import ./bird.nix; resolvers.bgp = import ./resolve.nix; "
      , [ "bird.nix", bird; "resolve.nix", resolve ]
      , Some "bgp" )
    | "bird", "root" -> "presentation = import ./bird.nix; ", [ "bird.nix", bird ], None
    | _ -> "", [], None
  in
  let api =
    Printf.sprintf
      "args: import ./runtime.nix (args // { %splan = args.lib.importJSON ./nix.json; })"
      scheduler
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
  let assets =
    match data.grammar with
    | None -> assets
    | Some _ -> ("syntax.nix", syntax) :: assets
  in
  ("schema.json", Json.encode (Schema_json.encode schema))
  :: ("nix.json", Json.encode (Plan.encode ~resolve:query schema plan))
  :: ("runtime.nix", runtime)
  :: (entry @ assets)
;;
