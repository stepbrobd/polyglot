{ lib, schema, plan, scope ? schema.root, service ? false }:
let
  presentations.bird.root = import ./presentations/bird;
  resolvers.bird.root = import ./presentations/bird/resolve.nix;
in
import ./runtime.nix {
  inherit lib schema plan scope service;
  resolver = resolvers.${schema.language}.${scope} or null;
  presentation = presentations.${schema.language}.${scope} or null;
}
