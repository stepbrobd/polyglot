{ lib, runtime, schema, name }:
let
  samples = import ./samples.nix { inherit lib name; };
  followUps = lib.optionalAttrs (name == "bind") {
    options = {
      fstrm-set-buffer-hint = [ 1024 ];
      fstrm-set-input-queue-size = [ 512 ];
      forward = [ "first" ];
    };
    "zone.primary" = {
      sig-signing-type = [ 65280 ];
      forward = [ "first" ];
    };
  };
  run = followUp: scope: fields:
    let
      inherit (runtime { inherit lib schema scope; }) render;
      sample = field: value:
        let result = builtins.tryEval (render { ${field} = value; }); in
        {
          inherit scope field value followUp;
          rendered = if result.success then result.value else null;
        };
    in
    lib.concatLists (lib.mapAttrsToList (field: map (sample field)) fields);
in
lib.concatLists (lib.mapAttrsToList (run false) samples ++ lib.mapAttrsToList (run true) followUps)
