{ lib, schema, plan, scope ? schema.root, service ? false }:
let
  presentations.bird.root = import ./presentations/bird;
in
import ./runtime.nix {
  inherit lib schema plan scope service;
  presentation = presentations.${schema.language}.${scope} or null;
}
