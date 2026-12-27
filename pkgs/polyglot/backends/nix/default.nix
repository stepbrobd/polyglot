{ lib, schema, scope ? schema.root }:
let
  presentations.bird.root = import ./presentations/bird;
in
import ./runtime.nix {
  inherit lib schema scope;
  presentation = presentations.${schema.language}.${scope} or null;
}
