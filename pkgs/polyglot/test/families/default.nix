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
      inherit (runtime { inherit lib schema scope; }) eval;
      sample = field: value:
        let
          settings.${field} = value;
          output = eval [{ inherit settings; }];
          result = builtins.tryEval output.text;
        in
        {
          inherit scope field value followUp;
          rendered = if result.success then result.value else null;
        } // lib.optionalAttrs (builtins.isAttrs value)
          (assert output.declared == settings; { inherit (output) document; });
    in
    lib.concatLists (lib.mapAttrsToList (field: map (sample field)) fields);
in
lib.concatLists (lib.mapAttrsToList (run false) samples ++ lib.mapAttrsToList (run true) followUps)
