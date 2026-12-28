{ lib, schema, plan, scope ? schema.root, service ? false }:
let
  presentations.bird.root = import ./presentations/bird;
  resolvers.bird.root = import ./presentations/bird/resolve.nix;
in
import ./runtime.nix {
  inherit lib schema plan scope service;
  resolver = resolvers.${schema.host.name}.${scope} or null;
  presentation = presentations.${schema.host.name}.${scope} or null;
}
